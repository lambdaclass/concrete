import Concrete.PremiseCatalog
import Lean.Environment
import Lean.Util.Path

/-!
# FIVE CHECKERS ON SLICE 0'S FINAL ROOTS (ROADMAP R-0762)

    lake build ConcreteSpec ConcreteSpecEvidence Concrete
    nix develop .#rootcheck --command lake env lean --run scripts/proofs/final_roots.lean RECORD
    nix develop .#rootcheck --command lake env lean --run scripts/proofs/final_roots.lean --update

Re-checks the final theorem roots (`Concrete/FinalRoots.lean`) and their dependency closure with five
checkers, each in the form it checks, and writes RECORD: one tab-separated row per checker with the
commit, architecture, checker version, form, wall time and peak RSS. Every checker run is limited
to `checkerMemory` bytes of address space (util-linux `prlimit --as`). Exit 0 when every check
holds, 1 when one fails, 2 when the run could not start (a tool, a build or the clean checkout is
missing). The libraries must be built first: this file imports the premise catalog, and
scripts/proofs/theorems.lean, which renders declarations here, imports all three libraries.
`--update` rewrites `final_roots/reference.golden` from the reference and runs no checker.

  R  the roots: `Concrete.FinalRoots` declares exactly one theorem per published statement of
     `Concrete.Premises.composed` (`<id>` and `<id>_image`), each without universe parameters, of
     type exactly that statement's proposition constant and with exactly the catalog's theorem as
     its value up to eta (the elaborator introduces the statement's implicit binders). The
     reference (`final_roots/Reference.lean`, elaborated here with warnings as errors) declares
     exactly the same theorems, of the same types and values.
  S  the pinned statements: the reference's statement closure (theorems.lean, PROOF_MODE=statements:
     the roots' statements, the standard axioms and the comparator's primitive constants, with
     every definition, inductive type and theorem statement they name, transitively, each in the
     kernel's view) equals `final_roots/reference.golden` line for line, SHA-256 included. The
     golden is the reviewed record of what slice 0 publishes; the reference is built from the
     checkout under test, and this is what makes it independent of that checkout.
  E  the exports, through scripts/proofs/external.sh's path: the toolchain's `leanexport` writes
     the roots' closure (with the constants the comparator looks up) and the reference's, exiting
     0 with nothing on standard error. For each, export_inventory.py's metadata names the pinned
     Lean release and format 3.1.0, and every declaration of the stream equals the one Lean
     built, in the canonical declaration form both export_inventory.py and theorems.lean render
     (PROOF_MODE=decls, PROOF_EXPORT_ROOT the exported module). The roots' stream holds every
     root as a theorem and declares only the standard axioms.
  L  `leanchecker --fresh Concrete.FinalRoots`: every constant of the roots module's `.olean`
     import closure, Lean core included, replayed into an empty kernel environment.
  4  `lean4lean --fresh Concrete.FinalRoots`: the same `.olean` closure, through lean4lean's kernel.
  C  `con-leche --verified --jobs=1` on the roots' stream (scripts/proofs/external.sh's flags).
  K  nanoda on the roots' stream, the standard axioms permitted, any other a hard error.
  P  `lake comparator`, sandboxed by `bwrap` (`COMPARATOR_BWRAP`; never `--inadvisably-no-sandbox`):
     inside the sandbox it runs `lake build` on the solution module (current, so it only checks
     that), exports `Concrete.FinalRoots`, compares each root's statement, and every constant it
     names, with the reference's export, checks the axioms against the standard three and replays
     the export through Lean's kernel. The reference is the trusted side, elaborated and exported
     here and handed over with `--challenge-from-export`.

NEGATIVE CONTROLS, each differing from the honest roots in the one property it targets and run
through every checker that targets it; a refusal counts only with the reason it names, and only
when the same checker accepts the honest roots in this run:
  D  a predicate the source-to-LCB statement names (`Concrete.Slice0EndToEnd.SourceLCBRefines`)
     weakened to its body `∨ True` in the reference's environment (theorems.lean PROOF_WEAKEN):
     S refuses it at exactly that declaration's golden line and the digest. The comparator cannot
     target this: a definition weakened in the checkout is weakened alike in the reference.
  X  a root handed the other root's proof. In `.olean` form, final_roots/CorruptedProof.lean adds
     it unchecked: L and 4 refuse it naming the root. In stream form, export_inventory.py `swap`
     (external.sh's control) gives the later root of the honest stream the earlier one's proof, so
     the stream differs from the accepted one only there: C refuses it naming the root,
     `leanchecker --from-export` (the kernel the comparator runs, here with its diagnostics)
     names it, and K's failed definitional-equality assertion and P's kernel rejection
     (`--solution-from-export`) can only be at it.
  W  final_roots/WeakenedStatement.lean: the source-to-LCB root states `True ∨ Slice0SourceToLCB`,
     honestly proved. P refuses it naming the root's statement. The kernels check proofs against
     the stated type and do not target statements.
  A  final_roots/NonstandardAxiom.lean: that root proved from an axiom stating it. P and K refuse
     the axiom by name; C declines it by name (exit 2: con-leche does not support non-standard
     axioms). L and 4 replay axioms and do not target axiom policy.
  T  P on the honest roots' stream, given by `--solution-from-export` as the controls are: P's
     control verdicts count only when it accepts this, so they are the controls' own and not a
     sandbox that failed to start.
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

/-- The address space each checker run may use (RLIMIT_AS, set by `prlimit`), 12 GiB: GitHub's
Linux runners have 16 GiB, and the largest run, the comparator, holds two parsed exports. A run
that needs more fails instead of driving the host into swap. -/
def checkerMemory : Nat := 12 * 1024 ^ 3

def requireEnv (name : String) : IO String := do
  match ← IO.getEnv name with
  | some v => if v.isEmpty then throw (IO.userError s!"{name} is empty") else pure v
  | none => throw (IO.userError s!"{name} is not set (run inside `nix develop .#rootcheck`)")

/-- Runs `cmd args` under GNU time (`CONCRETE_GNU_TIME`), which reports the child's wall time and
peak RSS into a file of its own, so the tool's output is untouched, and under `prlimit`, which
limits its address space to `checkerMemory` (inherited by every process it starts). -/
def timed (tmp : System.FilePath) (cmd : String) (args : Array String)
    (env : Array (String × Option String) := #[]) (cwd : Option System.FilePath := none) : IO Run := do
  let time ← requireEnv "CONCRETE_GNU_TIME"
  let report := tmp / "time.txt"
  let limited := #["prlimit", s!"--as={checkerMemory}", "--", cmd] ++ args
  let out ← IO.Process.output
    { cmd := time, args := #["-o", report.toString, "-f", "%e %M"] ++ limited, env, cwd }
  let lines := (← IO.FS.readFile report).splitOn "\n" |>.filter (· != "")
  -- GNU time writes "Command exited with non-zero status N" before the format line.
  let (seconds, rss) := match (lines.getLast?.getD "").splitOn " " with
    | [s, m] => (s, m)
    | _ => ("?", "?")
  return { code := out.exitCode, out := out.stdout ++ out.stderr, seconds, rssKiB := rss }

def capture (cmd : String) (args : Array String) (env : Array (String × Option String) := #[]) :
    IO String := do
  let out ← IO.Process.output { cmd, args, env }
  unless out.exitCode == 0 do
    throw (IO.userError s!"{cmd} {args} exited with {out.exitCode}: {out.stderr}")
  return out.stdout.trimAscii.toString

/-- Runs `cmd args` with its standard output written to `path` as it comes (an export runs to
hundreds of megabytes) and returns its exit code and standard error. -/
def toFile (cmd : String) (args : Array String) (path : System.FilePath)
    (env : Array (String × Option String) := #[]) : IO (UInt32 × String) := do
  let child ← IO.Process.spawn { cmd, args, env, stdin := .null, stdout := .piped, stderr := .piped }
  let err ← IO.asTask child.stderr.readToEnd (prio := .dedicated)
  IO.FS.withFile path .write fun h => do
    repeat
      let buf ← child.stdout.read ((1 : USize) <<< 20)
      if buf.isEmpty then break
      h.write buf
  let code ← child.wait
  return (code, ← IO.ofExcept err.get)

def lastLines (s : String) (n : Nat := 3) : String :=
  " / ".intercalate ((s.splitOn "\n").filter (· != "") |>.reverse.take n |>.reverse)

def has (out s : String) : Bool := (out.splitOn s).length > 1

def lines (s : String) : List String := (s.splitOn "\n").filter (· != "")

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

/-- The constants `lake comparator` compares besides the theorems it judges: Lake's
`Lake.Check.primitiveTargets` (src/lake/Lake/CLI/Check.lean of Lean v4.35.0, not exported by
Lake). A constant missing from an export makes the comparator refuse ("Const not found in
challenge"), so a longer list in a later toolchain fails closed. -/
def primitiveTargets : List Name :=
  [``Nat.add, ``Nat.sub, ``Nat.mul, ``Nat.pow, ``Nat.gcd, ``Nat.div, ``Nat.mod, ``Nat.beq,
   ``Nat.ble, ``Nat.land, ``Nat.lor, ``Nat.xor, ``Nat.shiftLeft, ``Nat.shiftRight,
   ``String.ofList, ``Char.ofNat, ``List, ``eagerReduce, ``Nat, ``String, ``String.mk, ``Char,
   ``optParam, ``autoParam, ``semiOutParam, ``outParam]

/-- What the comparator also exports with `Quot.sound` permitted: Lake's `builtinTargets`. -/
def builtinTargets : List Name := [``Quot, ``Quot.mk, ``Quot.lift, ``Quot.ind]

/-- The predicate control D weakens: the source-to-LCB statement's conclusion. -/
def weakenedPredicate : Name := `Concrete.Slice0EndToEnd.SourceLCBRefines

def goldenPath : System.FilePath := "scripts/proofs/final_roots/reference.golden"

def exportFormat : String := "3.1.0"

/-- The declarations module `m` contributes to `env`. -/
def moduleDecls (env : Environment) (m : Name) : IO (Array (Name × ConstantInfo)) := do
  let some idx := env.getModuleIdx? m | throw (IO.userError s!"{m} is not in the environment")
  return (env.constants.map₁.toArray.filter fun (n, _) => env.getModuleIdxFor? n == some idx)

/-- Lines in `a` and not in `b`. -/
def minus (a b : List String) : List String := a.filter (!b.contains ·)

/-- What a run does: write the record of every check, check only the roots and the pinned
statements (R, S, D; no checker), or rewrite the golden. -/
inductive Mode
  | record (path : System.FilePath)
  | check
  | update

/-- The tools and the commit a record names. -/
structure Tools where
  lean4lean : String
  conleche : String
  nanoda : String
  bwrap : String
  sha : String
  arch : String
  toolchain : String
  leanVersion : String
  lakeVersion : String

/-- The rootcheck shell's tools, and the commit: the record names one commit, so the checkout must
be exactly that commit. -/
def requireTools : IO Tools := do
  let bwrap ← requireEnv "COMPARATOR_BWRAP"
  unless ← System.FilePath.pathExists bwrap do throw (IO.userError s!"no sandbox at {bwrap}")
  discard <| requireEnv "CONCRETE_GNU_TIME"
  discard <| capture "prlimit" #["--version"]
  let sha ← capture "git" #["rev-parse", "HEAD"]
  let dirty ← capture "git" #["status", "--porcelain", "--untracked-files=no"]
  unless dirty.isEmpty do
    throw (IO.userError s!"the checkout differs from {sha}; commit before recording:\n{dirty}")
  return { bwrap, sha
           lean4lean := ← requireEnv "CONCRETE_LEAN4LEAN"
           conleche := ← requireEnv "CONCRETE_CONLECHE"
           nanoda := ← requireEnv "CONCRETE_NANODA"
           arch := ← capture "uname" #["-sm"]
           toolchain := (← IO.FS.readFile "lean-toolchain").trimAscii.toString
           leanVersion := ← capture "lean" #["--version"]
           lakeVersion := ← capture "lake" #["--version"] }

def main (args : List String) : IO UInt32 := do
  let mode : Option Mode := match args with
    | ["--update"] => some .update
    | ["--check"] => some .check
    | [path] => if path.startsWith "-" then none else some (.record path)
    | _ => none
  let some mode := mode
    | IO.eprintln "usage: lake env lean --run scripts/proofs/final_roots.lean (RECORD | --check | --update)"
      return 2
  let tally ← IO.mkRef ({} : Tally)
  let root ← IO.currentDir
  let tmp ← IO.FS.createTempDir
  try
    let leanPath := (← IO.getEnv "LEAN_PATH").getD ""
    let childEnv : Array (String × Option String) := #[("LEAN_PATH", some s!"{leanPath}:{tmp}")]
    initSearchPath (← findSysroot) [tmp]
    let roots := expectedRoots
    let rootNames := roots.map (·.name)
    if roots.isEmpty then throw (IO.userError "the premise catalog publishes no composed theorem")
    let inv := #["scripts/proofs/export_inventory.py"]

    -- The trusted side and the controls, elaborated as the libraries are (warnings as errors).
    let elaborate (name : String) : IO Bool := do
      let olean := (tmp / s!"{name}.olean").toString
      let flags := #["-DwarningAsError=true", "-DautoImplicit=false", "-o", olean]
      let out ← IO.Process.output
        { cmd := "lean", args := flags.push s!"scripts/proofs/final_roots/{name}.lean", env := childEnv }
      unless out.exitCode == 0 do
        no tally s!"{name}.lean does not elaborate: {lastLines (out.stdout ++ out.stderr)}"
      return out.exitCode == 0
    -- The reference's statement closure as golden lines: the index, then the SHA-256 of the
    -- rendering with the number of declarations.
    let statements (weaken : Option Name) : IO (List String) := do
      let out := tmp / "statements.txt"
      let index := tmp / "statements.idx"
      let targets := rootNames ++ standardAxioms ++ primitiveTargets
      let vars := #[("PROOF_MODE", some "statements"), ("PROOF_EXPORT_ROOT", some "Reference"),
        ("PROOF_TARGETS", some (" ".intercalate (targets.map toString))),
        ("PROOF_OUT", some out.toString), ("PROOF_INDEX", some index.toString),
        ("PROOF_WEAKEN", weaken.map toString)]
      let r ← IO.Process.output
        { cmd := "lean", args := #["scripts/proofs/theorems.lean"], env := childEnv ++ vars }
      unless r.exitCode == 0 do
        throw (IO.userError s!"theorems.lean PROOF_MODE=statements: {lastLines (r.stdout ++ r.stderr)}")
      let idx := lines (← IO.FS.readFile index)
      let sha := (← capture "sha256sum" #[out.toString]).splitOn " " |>.headD ""
      return s!"sha256\t{sha}\t{idx.length}" :: idx

    let tools? ← match mode with
      | .record _ => some <$> requireTools
      | _ => pure none
    let build ← IO.Process.output { cmd := "lake", args := #["build", "Concrete.FinalRoots"] }
    unless build.exitCode == 0 do
      throw (IO.userError s!"lake build Concrete.FinalRoots failed: {lastLines build.stdout 10}")
    if let .update := mode then
      unless ← elaborate "Reference" do throw (IO.userError "the reference does not elaborate")
      let golden ← statements none
      IO.FS.writeFile goldenPath ("\n".intercalate golden ++ "\n")
      IO.println s!"wrote {goldenPath}: {golden.headD ""}"
      return 0
    if let some t := tools? then IO.println s!"=== final roots at {t.sha} on {t.arch} ==="

    IO.println "=== R: roots ==="
    let env ← importModules #[{ module := `Concrete.FinalRoots }] {}
    -- Exactly the roots, each of its statement and proof (both the roots and the reference).
    let checkRoots (label : String) (declared : Array (Name × ConstantInfo)) : IO Unit := do
      for r in roots do
        match declared.find? (·.1 == r.name) with
        | some (_, .thmInfo v) =>
          if v.levelParams.isEmpty && v.type == .const r.statement [] && v.value.eta == .const r.proof [] then
            ok tally s!"{label}: {r.name} : {r.statement} := {r.proof}"
          else no tally s!"{label}: {r.name} is not exactly `{r.statement} := {r.proof}`"
        | _ => no tally s!"{label} does not declare the theorem {r.name}"
      let extra := declared.filter fun (n, _) => !rootNames.contains n
      if extra.isEmpty then ok tally s!"{label} declares only the {roots.length} catalog roots"
      else no tally s!"{label} declares more than the roots: {extra.map (·.1)}"
    checkRoots "Concrete.FinalRoots" (← moduleDecls env `Concrete.FinalRoots)
    let refOk ← elaborate "Reference"
    if refOk then
      let refEnv ← importModules #[{ module := `Reference }] {}
      checkRoots "the reference" (← moduleDecls refEnv `Reference)

    IO.println "=== S, D: the reference's statements, pinned ==="
    let golden := lines (← IO.FS.readFile goldenPath)
    if refOk then
      let computed ← statements none
      let (missing, added) := (minus golden computed, minus computed golden)
      if missing.isEmpty && added.isEmpty then
        ok tally s!"the reference's statement closure equals {goldenPath} ({golden.headD ""})"
      else no tally s!"the reference's statement closure differs from {goldenPath}: {missing.length} \
        golden lines missing, first {missing.take 3}; {added.length} lines added, first {added.take 3}"
      -- D: exactly the weakened declaration's line changes, and the digest.
      let weak ← statements (some weakenedPredicate)
      let changed := fun (ls : List String) => ls.map fun l => (l.splitOn "\t").headD ""
      let expected := ["sha256", weakenedPredicate.toString]
      let (wMissing, wAdded) := (minus golden weak, minus weak golden)
      if changed wMissing == expected && changed wAdded == expected then
        ok tally s!"D: {weakenedPredicate} weakened to `∨ True` changes exactly its golden line and the digest"
      else no tally s!"D: weakening {weakenedPredicate}: golden lines missing {changed wMissing}, added {changed wAdded}"

    let some ⟨lean4lean, conleche, nanoda, bwrap, sha, arch, toolchain, leanVersion, lakeVersion⟩ := tools?
      | let t ← tally.get
        IO.println s!"PROOF-FINAL-ROOTS (R, S, D): PASS={t.pass} FAIL={t.fail}"
        return if t.fail == 0 then 0 else 1
    let .record recordPath := mode | return 2
    let rev (dir : String) : IO String := return (← IO.FS.readFile (dir ++ "/rev")).trimAscii.toString

    IO.println "=== E: exports ==="
    let targets := (rootNames ++ standardAxioms ++ primitiveTargets ++ builtinTargets).toArray.map toString
    -- leanexport can panic on a name it cannot resolve and still exit 0, so its standard error
    -- must be empty; its metadata must name the pinned release and format.
    let exportModule (module : String) (path : System.FilePath) : IO Bool := do
      let (code, err) ← toFile "leanexport" (#[module, "--"] ++ targets) path childEnv
      unless code == 0 && err.isEmpty do
        no tally s!"leanexport {module}: exit {code}: {lastLines err}"; return false
      let info := (← capture "python3" (inv ++ #["meta", path.toString])).splitOn " "
      match info with
      | [leanV, exporterV, format] =>
        if s!"leanprover/lean4:v{leanV}" == toolchain && format == exportFormat then
          ok tally s!"leanexport {module}: {(← path.metadata).byteSize} bytes, Lean {leanV}, exporter {exporterV}, format {format}"
          return true
        no tally s!"leanexport {module}: metadata Lean {leanV} format {format}, expected {toolchain} format {exportFormat}"
        return false
      | _ => no tally s!"leanexport {module}: unreadable metadata {info}"; return false
    -- Declaration fidelity (external.sh's S step): the stream's declarations rendered from the
    -- stream and from the environment of the exported module, compared byte for byte.
    let fidelity (module : String) (path : System.FilePath) : IO Bool := do
      let names := tmp / "names.txt"
      let fromLean := tmp / "decls-lean.txt"
      let fromExport := tmp / "decls-export.txt"
      let (c1, e1) ← toFile "python3" (inv ++ #["names", path.toString]) names
      let vars := #[("PROOF_MODE", some "decls"), ("PROOF_EXPORT_ROOT", some module),
        ("PROOF_NAMES", some names.toString), ("PROOF_OUT", some fromLean.toString)]
      let r ← IO.Process.output
        { cmd := "lean", args := #["scripts/proofs/theorems.lean"], env := childEnv ++ vars }
      let (c2, e2) ← toFile "python3" (inv ++ #["decls", path.toString]) fromExport
      unless c1 == 0 && r.exitCode == 0 && c2 == 0 do
        no tally s!"{module}: declarations could not be rendered: {lastLines (e1 ++ r.stdout ++ r.stderr ++ e2)}"
        return false
      let declared := (lines (← IO.FS.readFile names)).length
      let cmp ← IO.Process.output { cmd := "cmp", args := #[fromLean.toString, fromExport.toString] }
      if cmp.exitCode == 0 then
        ok tally s!"{module}: all {declared} exported declarations equal Lean's own, in the kernel's view"
        return true
      no tally s!"{module}: an exported declaration differs from Lean's: {lastLines (cmp.stdout ++ cmp.stderr)}"
      return false
    let encoded (ns : List Name) : IO (List String) := do
      let file := tmp / "encode.txt"
      let noModules := tmp / "no-modules.txt"
      IO.FS.writeFile file ("\n".intercalate (ns.map toString) ++ "\n")
      IO.FS.writeFile noModules ""
      let out ← capture "lean" #["--run", "scripts/proofs/export_anchors.lean", file.toString, noModules.toString]
      return (lines out).map fun l => (l.splitOn "\t").getLastD ""
    let rootsPath := tmp / "roots.ndjson"
    let rootsOk := (← exportModule "Concrete.FinalRoots" rootsPath) && (← fidelity "Concrete.FinalRoots" rootsPath)
    let rootsEnc ← encoded rootNames
    if rootsOk then
      let thms := lines (← capture "python3" (inv ++ #["theorems", rootsPath.toString]))
      let axs := lines (← capture "python3" (inv ++ #["axioms", rootsPath.toString]))
      let stdEnc ← encoded standardAxioms
      if rootsEnc.all thms.contains then ok tally "every root is a theorem of the roots' stream"
      else no tally s!"roots missing from the stream (encoded): {rootsEnc.filter (!thms.contains ·)}"
      if axs.all stdEnc.contains then ok tally s!"the roots' stream declares only standard axioms ({axs.length})"
      else no tally s!"the roots' stream declares non-standard axioms (encoded): {axs.filter (!stdEnc.contains ·)}"
    let refPath := tmp / "reference.ndjson"
    let refStreamOk := refOk && (← exportModule "Reference" refPath) && (← fidelity "Reference" refPath)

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
    let comparatorOk (r : Run) : Bool :=
      r.code == 0 && has r.out "Your solution is okay!" && !has r.out "Sandbox disabled"

    IO.println "=== L, 4: the .olean closure ==="
    let lc ← timed tmp "leanchecker" #["--fresh", "Concrete.FinalRoots"] childEnv
    let lcOk := lc.code == 0 && !has lc.out "found a problem"
    row "leanchecker" leanVersion "olean --fresh" lc (if lcOk then "accepted" else "REFUSED")
    if lcOk then ok tally s!"leanchecker --fresh accepts Concrete.FinalRoots ({lc.seconds}s, {lc.rssKiB} KiB)"
    else no tally s!"leanchecker --fresh: {lc.code} {lastLines lc.out}"
    let l4 ← timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "Concrete.FinalRoots"] childEnv
    let l4Checked := (l4.out.splitOn "\n").find? (·.startsWith "checked ") |>.getD ""
    let l4Ok := l4.code == 0 && !l4Checked.isEmpty && !has l4.out "found a problem"
    row "lean4lean" s!"digama0/lean4lean {← rev lean4lean}" "olean --fresh" l4 (if l4Ok then l4Checked else "REFUSED")
    if l4Ok then ok tally s!"lean4lean --fresh accepts Concrete.FinalRoots ({l4Checked}, {l4.seconds}s, {l4.rssKiB} KiB)"
    else no tally s!"lean4lean --fresh: {l4.code} {lastLines l4.out}"

    IO.println "=== C, K: the stream ==="
    let mut cOk := false
    let mut kOk := false
    if rootsOk then
      let c ← conlecheRun rootsPath
      let cLine := (c.out.splitOn "\n").find? (·.startsWith "con-leche: accepted ") |>.getD ""
      cOk := c.code == 0 && cLine.endsWith " declarations (--verified)"
      row "con-leche" s!"leanprover/con-leche {← rev conleche}" "ndjson --verified --jobs=1" c (if cOk then cLine else "REFUSED")
      if cOk then ok tally s!"{cLine} ({c.seconds}s, {c.rssKiB} KiB)" else no tally s!"con-leche: {c.code} {lastLines c.out}"
      let k ← nanodaRun rootsPath
      let kLine := (k.out.splitOn "\n").find? (·.startsWith "Checked ") |>.getD ""
      kOk := k.code == 0 && kLine.endsWith " declarations with no errors"
      row "nanoda" s!"ammkrn/nanoda_lib {← rev nanoda}" "ndjson" k (if kOk then kLine else "REFUSED")
      if kOk then ok tally s!"nanoda: {kLine} ({k.seconds}s, {k.rssKiB} KiB)" else no tally s!"nanoda: {k.code} {lastLines k.out}"
    else no tally "C, K: not run, the roots' stream is not qualified (E)"

    IO.println "=== P, T: comparator, sandboxed ==="
    let mut tOk := false
    if refStreamOk then
      let p ← comparator none
      let pOk := comparatorOk p
      row "comparator" s!"lake comparator ({lakeVersion})" "olean (built beforehand), exported in bwrap" p
        (if pOk then "accepted" else "REFUSED")
      if pOk then ok tally s!"lake comparator accepts the roots against the reference, sandboxed ({p.seconds}s, {p.rssKiB} KiB)"
      else no tally s!"lake comparator (sandboxed): {p.code} {lastLines p.out 5}"
      if rootsOk then
        let t ← comparator rootsPath
        tOk := comparatorOk t
        if tOk then ok tally "T: the comparator accepts the honest roots' stream given as an export"
        else no tally s!"T: the comparator on the honest roots' stream: {t.code} {lastLines t.out}"
    else no tally "P, T: not run, the reference's stream is not qualified (S, E)"

    IO.println "=== X, W, A: controls ==="
    -- A refusal counts only with its reason and when the same checker accepts the honest roots.
    let refuses (label : String) (honest : Bool) (r : Run) (code : Option UInt32) (reasons : List String) : IO Unit :=
      if !honest then
        no tally s!"{label}: not judged, the same checker does not accept the honest roots in this run"
      else if r.code != 0 && code.all (· == r.code) && reasons.all (has r.out) then
        ok tally s!"{label}: refused ({" / ".intercalate reasons})"
      else no tally s!"{label}: expected a refusal with {reasons}, got {r.code}: {lastLines r.out}"
    let root0 := rootNames.headD .anonymous
    if ← elaborate "CorruptedProof" then
      refuses "X leanchecker --fresh" lcOk (← timed tmp "leanchecker" #["--fresh", "CorruptedProof"] childEnv) none
        [s!"declaration type mismatch, '{root0}'"]
      refuses "X lean4lean --fresh" l4Ok (← timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "CorruptedProof"] childEnv) none
        [s!"at {root0}: (kernel) declaration type mismatch"]
    if rootsOk then
      let x := tmp / "swapped.ndjson"
      match rootsEnc with
      | [a, b] =>
        match (← capture "python3" (inv ++ #["swap", rootsPath.toString, a, b, x.toString])).splitOn " " with
        | [receiver, donor, _, _] =>
          ok tally s!"X: the roots' stream with {receiver} given {donor}'s proof"
          refuses "X con-leche" cOk (← conlecheRun x) (some 1) [s!"type mismatch in theorem {receiver} "]
          refuses "X leanchecker --from-export" lcOk (← timed tmp "leanchecker" #["--from-export", x.toString]) (some 1)
            [s!"Lean default kernel rejects the solution: while replaying declaration '{receiver}'",
             s!"declaration type mismatch, '{receiver}'"]
          refuses "X nanoda" kOk (← nanodaRun x) none ["assertion failed: self.def_eq"]
          refuses "X comparator" tOk (← comparator x) (some 1) ["Lean default kernel rejected the solution"]
        | other => no tally s!"X: unexpected swap report {other}"
      | other => no tally s!"X: the stream control swaps exactly two roots' proofs, the catalog has {other.length} roots"
    let controlStream (name : String) : IO (Option System.FilePath) := do
      unless ← elaborate name do return none
      let path := tmp / s!"{name}.ndjson"
      return if ← exportModule name path then some path else none
    if let some w ← controlStream "WeakenedStatement" then
      refuses "W comparator" tOk (← comparator w) (some 1)
        [s!"Challenge and solution theorem statement do not match: '{root0}'"]
    if let some a ← controlStream "NonstandardAxiom" then
      let axiomName := "Concrete.FinalRootsControl.assumed"
      refuses "A comparator" tOk (← comparator a) (some 1) [s!"Illegal axiom detected: '{axiomName}'"]
      refuses "A nanoda" kOk (← nanodaRun a) none [s!"unpermitted axiom \"{axiomName}\""]
      refuses "A con-leche (declines)" cOk (← conlecheRun a) (some 2) [s!"non-standard axiom ({axiomName})"]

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
