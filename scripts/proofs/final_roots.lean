import Concrete.Premises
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

  R  the roots: `Concrete.FinalRoots` declares exactly one theorem per published statement: for
     each composed theorem of `Concrete.Premises.composed`, `<id>` and `<id>_image`, and for Slice
     0's published end theorem (`Concrete.Premises.endTheorem`), `<id>_bytes`, where `<id>` is the
     composed theorem it restates from the bytes (`Concrete.Premises.endRoot`) and its statement is
     the byte statement of the registered chain it is the byte root of (`expectedRoots`). Each is
     without universe parameters, of type exactly that statement's proposition constant and with
     exactly the catalog's or the chain's theorem as its value up to eta (the elaborator introduces
     the statement's implicit binders). The reference (`final_roots/Reference.lean`, elaborated
     here with warnings as errors) declares exactly the same theorems, of the same types and
     values. Control: the roots module's declarations without the end theorem's root are refused,
     naming it.
  S  the pinned statements: the reference's statement closure (theorems.lean, PROOF_MODE=statements:
     the roots' statements, the standard axioms and the comparator's primitive constants, with
     every definition, inductive type and theorem statement they name, transitively, each in the
     kernel's view) equals `final_roots/reference.golden` line for line, in order, SHA-256
     included (and the comparison refuses the golden's own rows reordered or repeated). The
     golden is the reviewed record of what slice 0 publishes; the reference is built from the
     checkout under test, and this is what makes it independent of that checkout. Control: the
     closure of the roots without the end theorem's differs from the golden, which holds the end
     theorem's statement and the closure without it does not.
  E  the exports: the toolchain's `leanexport` writes the roots' closure (with the constants the
     comparator looks up) and the reference's, exiting 0 with nothing on standard error, and each
     stream is qualified by external.sh's own path (`external.sh qualify`): export_inventory.py's
     metadata names the pinned Lean release and format 3.1.0, and every declaration of the stream
     equals the one Lean built, in the canonical declaration form both export_inventory.py and
     theorems.lean render (PROOF_MODE=decls, PROOF_EXPORT_ROOT the exported module). The roots'
     stream also holds every root as a theorem and declares only the standard axioms, and on it
     the fidelity comparison reports a definition forged under unchanged statements (external.sh's
     F controls).
  L  `leanchecker --fresh Concrete.FinalRoots`: every constant of the roots module's `.olean`
     import closure, Lean core included, replayed into an empty kernel environment.
  4  `lean4lean --fresh Concrete.FinalRoots`: the same `.olean` closure, through lean4lean's kernel.
  C  `con-leche --verified --jobs=1` on the roots' stream (scripts/proofs/external.sh's flags).
  K  nanoda on the roots' stream, the standard axioms permitted, any other a hard error.
  P  `lake comparator`, sandboxed by `bwrap` (`COMPARATOR_BWRAP`; never `--inadvisably-no-sandbox`):
     inside the sandbox it runs `lake build` on the solution module (current, so it only checks
     that), exports `Concrete.FinalRoots`, compares each root's statement, and every constant it
     names, with the reference's export, checks the axioms against the standard three and replays
     the export through Lean's kernel, twice: as the external kernel `diagnosticKernel`
     (`leanchecker --from-export`, whose refusal names the declaration) and as its own silent
     run. The reference is the trusted side, elaborated and exported here and handed over with
     `--challenge-from-export`, and only when S holds (`challenge`): with any line or the digest
     differing from the golden, no challenge is exported, the comparator does not run, no verdict
     of it is recorded and the run fails. The comparator takes its challenge only as a
     `Challenge golden`, which carries the proof that its closure is the golden's text.

NEGATIVE CONTROLS, each differing from the honest roots in the one property it targets and run
through every checker that targets it; a refusal counts only with the reason it names, and only
when the same checker accepts the honest roots in this run:
  D  a stale digest: the golden's rows under the digest of the reference with a predicate the
     source-to-LCB statement names (`Concrete.Slice0EndToEnd.SourceLCBRefines`) weakened to its
     body `∨ True` (theorems.lean PROOF_WEAKEN), as a weakening whose 64-bit row hash collided
     would read. It differs from the golden only in the digest, so a gate comparing the rows alone
     admits it; the comparator's gate (`challenge`, the one P goes through) never invokes the
     export for it, and does once for the honest closure. The comparator itself cannot target
     this: a definition weakened in the checkout is weakened alike in the reference, so the gate
     is what keeps it from a verdict. (S also locates that weakening: exactly the predicate's
     golden line and the digest change.)
  X  a root handed another root's proof (of the first two roots, the composed theorem's and its
     image step's). In `.olean` form, final_roots/CorruptedProof.lean adds it unchecked: L and 4
     refuse it naming the root. In stream form, export_inventory.py `swap` (external.sh's control)
     gives the later of those roots in the honest stream the earlier one's proof, so the stream
     differs from the accepted one only there: C refuses it naming the root; P compares its
     statements and axioms equal and its kernel refuses it naming the root and the type mismatch;
     K panics at a failed definitional-equality assertion (exit 101), which names no declaration
     and can only be at the root.
  Y  X's sibling: the producer's theorems of those two roots (export targets of every stream)
     swapped the same way, a kernel refusal at a declaration other than a root. C and P refuse it
     naming that theorem, as they name X's root. It is there for attribution: reasons that did not name the
     receiver (a kernel refusal anywhere) would hold for both X and Y.
  W  final_roots/WeakenedStatement.lean: the source-to-LCB root states `True ∨ Slice0SourceToLCB`,
     proved by the producer's proof injected. P refuses it naming the root's statement. The
     kernels check proofs against the stated type and do not target statements.
  A  final_roots/NonstandardAxiom.lean: that root proved from an axiom stating it. P and K refuse
     the axiom by name; C declines it by name (exit 2: con-leche does not support non-standard
     axioms). L and 4 replay axioms and do not target axiom policy.
     W's and A's streams pass E's metadata and declaration-fidelity checks (the roots-as-theorems,
     axiom-allowlist and F checks are the roots' stream's) and carry the producer's proofs (every
     stream is exported with them as targets); `leanchecker --from-export` must replay each, so
     neither has a defect Lean's kernel finds. Lean's kernel accepts both: neither a weakened
     statement nor an axiom is a kernel error, so no kernel run targets them.
  attribution: no control's refusal reasons, exit code included, hold for another control's
     refusal by the same checker (comparator: X, Y, W, A; con-leche: X, Y, A; nanoda: X, A), so
     none of these refusals passes for another of them. nanoda's X reasons name no declaration
     and would hold for Y, so nanoda does not run Y: its X attribution rests on the stream
     differing from the accepted one only at the root.
  T  P on the honest roots' stream, given by `--solution-from-export` as the controls are: the
     comparator runs a control only under the challenge with which it accepts this, so its
     verdicts are the controls' own and not a sandbox that failed to start.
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

/-- Lines as a file holds them, each ended by a line feed. -/
def render (ls : List String) : String := String.join (ls.map (· ++ "\n"))

/-! ## The roots -/

structure Root where
  name : Name
  statement : Name
  proof : Name

/-- One root per published statement: each composed theorem of the premise catalog and its image
step, then Slice 0's published end theorem (`Concrete.Premises.endTheorem`) at the byte statement of
the registered chain it is the byte root of (`Concrete.Premises.endChain`), named after the composed
theorem that chain's root is. An end theorem that is the byte root of no registered chain, or whose
chain's root is no composed theorem, is an error: the gate would otherwise re-check a root set
without it. -/
def expectedRoots : Except String (List Root) := do
  let composed := Concrete.Premises.composed.flatMap fun (c : Concrete.Premises.ComposedTheorem) =>
    [⟨`Concrete.FinalRoots ++ .mkSimple c.id, c.proposition, c.theoremName⟩,
     ⟨`Concrete.FinalRoots ++ .mkSimple (c.id ++ "_image"), c.imageStatement, c.imageTheorem⟩]
  let end_ := Concrete.Premises.endTheorem
  let some chain := Concrete.Premises.endChain end_
    | throw s!"the end theorem {end_} is the byte root of no registered chain"
  let some (_, statement) := chain.bytes
    | throw s!"the end theorem {end_}'s chain has no byte root"
  let some c := Concrete.Premises.composed.find? (·.theoremName == chain.root)
    | throw s!"the end theorem {end_} restates {chain.root}, which is no composed theorem"
  return composed ++ [⟨`Concrete.FinalRoots ++ .mkSimple (c.id ++ "_bytes"), statement, end_⟩]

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

/-- The name the comparator's configuration gives Lean's kernel run with its diagnostics. -/
def diagnosticKernel : String := "leanchecker (diagnostics)"

/-- The predicate control D weakens: the source-to-LCB statement's conclusion. -/
def weakenedPredicate : Name := `Concrete.Slice0EndToEnd.SourceLCBRefines

def goldenPath : System.FilePath := "scripts/proofs/final_roots/reference.golden"

/-- The declarations module `m` contributes to `env`. -/
def moduleDecls (env : Environment) (m : Name) : IO (Array (Name × ConstantInfo)) := do
  let some idx := env.getModuleIdx? m | throw (IO.userError s!"{m} is not in the environment")
  return (env.constants.map₁.toArray.filter fun (n, _) => env.getModuleIdxFor? n == some idx)

/-- The positions (from 1) where `a` and `b` differ, with both lines (empty past either's end). -/
def differing (a b : List String) : List (Nat × String × String) :=
  let (a, b) := (a.toArray, b.toArray)
  (List.range (max a.size b.size)).filterMap fun i =>
    let (x, y) := (a.getD i "", b.getD i "")
    if x == y then none else some (i + 1, x, y)

/-- S: a statement closure is the golden's text line for line, in order, its digest line included,
so a reordered, repeated or dropped row differs too. -/
def pinned (golden : String) (closure : List String) : Bool := golden == render closure

/-- The comparator's challenge: the reference's stream `stream`, for a statement closure pinned to
`golden` (S), with the proof that it is. The comparator (`comparator` in `main`) takes its
challenge only as this type, so it runs on no stream that `challenge` did not admit. The
constructor is private, but Lean's `private` is file-scoped: within this file what the type
enforces is the proof field (no value exists without a proof that its closure is the golden's
text), and `challenge` is the one place that builds it, so the stream is the one exported for
that closure. -/
structure Challenge (golden : String) where
  private mk ::
  closure : List String
  isPinned : pinned golden closure = true
  stream : System.FilePath

/-- The gate P goes through: exports and qualifies the reference's stream (`exportStream`, writing
`stream`) only when its statement closure is pinned (S). With any line or the digest differing,
`exportStream` is never invoked and there is no challenge, so the comparator neither runs nor is
recorded. -/
def challenge (golden : String) (closure : List String) (stream : System.FilePath)
    (exportStream : IO Bool) : IO (Option (Challenge golden)) :=
  if h : pinned golden closure = true then do
    return if ← exportStream then some ⟨closure, h, stream⟩ else none
  else pure none

/-- A run refused with the given exit code (any nonzero one with `none`), its output naming every
reason. -/
def refusedFor (r : Run) (code : Option UInt32) (reasons : List String) : Bool :=
  r.code != 0 && code.all (· == r.code) && reasons.all (has r.out)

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
    let roots ← IO.ofExcept (expectedRoots.mapError IO.userError)
    let rootNames := roots.map (·.name)
    let some endRoot := roots.find? (·.proof == Concrete.Premises.endTheorem)
      | throw (IO.userError s!"no root states the end theorem {Concrete.Premises.endTheorem}")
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
    let statements (weaken : Option Name) (judged : List Name := rootNames) : IO (List String) := do
      let out := tmp / "statements.txt"
      let index := tmp / "statements.idx"
      let targets := judged ++ standardAxioms ++ primitiveTargets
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
      IO.FS.writeFile goldenPath (render golden)
      IO.println s!"wrote {goldenPath}: {golden.headD ""}"
      return 0
    if let some t := tools? then IO.println s!"=== final roots at {t.sha} on {t.arch} ==="

    IO.println "=== R: roots ==="
    let env ← importModules #[{ module := `Concrete.FinalRoots }] {}
    -- Exactly the roots, each of its statement and proof (both the roots and the reference): the
    -- verdict on each root and on the extra declarations, true when it holds.
    let rootVerdicts (label : String) (declared : Array (Name × ConstantInfo)) : List (Bool × String) :=
      let each := roots.map fun r =>
        match declared.find? (·.1 == r.name) with
        | some (_, .thmInfo v) =>
          if v.levelParams.isEmpty && v.type == .const r.statement [] && v.value.eta == .const r.proof [] then
            (true, s!"{label}: {r.name} : {r.statement} := {r.proof}")
          else (false, s!"{label}: {r.name} is not exactly `{r.statement} := {r.proof}`")
        | _ => (false, s!"{label} does not declare the theorem {r.name}")
      let extra := declared.filter fun (n, _) => !rootNames.contains n
      each ++ [if extra.isEmpty then (true, s!"{label} declares only the {roots.length} roots")
        else (false, s!"{label} declares more than the roots: {extra.map (·.1)}")]
    let checkRoots (label : String) (declared : Array (Name × ConstantInfo)) : IO Unit := do
      for (holds, msg) in rootVerdicts label declared do
        if holds then ok tally msg else no tally msg
    let rootDecls ← moduleDecls env `Concrete.FinalRoots
    checkRoots "Concrete.FinalRoots" rootDecls
    -- Control: the roots module without the end theorem's root is refused, for that root alone.
    let dropped := rootDecls.filter (·.1 != endRoot.name)
    let refusals := (rootVerdicts "the roots without the end theorem" dropped).filter (!·.1)
    if dropped.size + 1 == rootDecls.size &&
        refusals.map (·.2) == [s!"the roots without the end theorem does not declare the theorem {endRoot.name}"] then
      ok tally s!"R refuses the roots without the end theorem's root {endRoot.name}, naming it alone"
    else no tally s!"R: the roots without {endRoot.name} give the refusals {refusals.map (·.2)}"
    let refOk ← elaborate "Reference"
    if refOk then
      let refEnv ← importModules #[{ module := `Reference }] {}
      checkRoots "the reference" (← moduleDecls refEnv `Reference)

    IO.println "=== S, D: the reference's statements, pinned ==="
    let goldenText ← IO.FS.readFile goldenPath
    let golden := goldenText.splitOn "\n"
    let matchesGolden := pinned goldenText
    -- S holds only when the reference elaborates and its closure is the golden; the comparator's
    -- challenge is exported only then (`challenge`, P).
    let mut closure : Option (List String) := none
    if refOk then
      let computed ← statements none
      closure := some computed
      let sOk := matchesGolden computed
      if sOk then
        ok tally s!"the reference's statement closure equals {goldenPath} line for line ({golden.headD ""})"
      else
        let diff := differing golden ((render computed).splitOn "\n")
        no tally s!"the reference's statement closure differs from {goldenPath}: {diff.length} lines \
          differ (line, golden, computed), first {diff.take 3}"
      -- S's comparison refuses the golden's own rows reordered (the last two swapped) or repeated
      -- (the last one twice): the same lines, so only order and multiplicity can tell them apart.
      let rows := computed.dropLast
      let last := computed.getLastD ""
      let swapped := rows.dropLast ++ [last, rows.getLastD ""]
      let repeated := computed ++ [last]
      if sOk && rows.length ≥ 2 && !matchesGolden swapped && !matchesGolden repeated then
        ok tally "S refuses the golden's rows reordered or repeated"
      else no tally "S: a reordered or repeated golden row would pass, or S did not hold"
      -- S locates a predicate the statements name, weakened in the reference's environment: exactly
      -- its golden line changes, and the digest; every other line keeps its place.
      let weak ← statements (some weakenedPredicate)
      let weakLines := (render weak).splitOn "\n"
      let changed := (differing golden weakLines).map fun (_, g, _) => (g.splitOn "\t").headD ""
      if golden.length == weakLines.length && changed == ["sha256", weakenedPredicate.toString] then
        ok tally s!"S: {weakenedPredicate} weakened to `∨ True` changes exactly its golden line and the digest"
      else no tally s!"S: weakening {weakenedPredicate} changes the lines of {changed}, {weakLines.length} lines for {golden.length}"
      -- S refuses the roots without the end theorem: the golden pins its statement, which the
      -- closure of the other roots does not hold.
      let withoutEnd ← statements none (rootNames.filter (· != endRoot.name))
      let rowOf (n : Name) (ls : List String) := ls.any fun l => (l.splitOn "\t").headD "" == n.toString
      if sOk && !matchesGolden withoutEnd && rowOf endRoot.statement golden &&
          !rowOf endRoot.statement withoutEnd then
        ok tally s!"S refuses the closure of the roots without the end theorem's ({endRoot.statement} is pinned)"
      else no tally s!"S: the closure without the end theorem's root matches the golden or keeps {endRoot.statement} (S must hold)"
      -- D: the golden's rows under the weakened reference's digest (a weakening whose 64-bit row
      -- hash collided). Only the digest differs from the golden, so a gate that compared the rows
      -- alone would admit it; the gate P goes through (`challenge`) must not invoke the export
      -- for it, and must for the honest closure.
      let stale := weak.headD "" :: computed.tail
      let digestOnly := stale.tail == golden.tail.dropLast && stale.headD "" != golden.headD ""
      let exports ← IO.mkRef 0
      let probe : IO Bool := do exports.modify (· + 1); pure true
      let staleGate ← challenge goldenText stale (tmp / "probe.ndjson") probe
      let staleExports ← exports.get
      let honestGate ← challenge goldenText computed (tmp / "probe.ndjson") probe
      if sOk && digestOnly && staleGate.isNone && staleExports == 0 && honestGate.isSome && (← exports.get) == 1 then
        ok tally "D: a stale digest over the golden's rows gets no challenge exported, and the honest closure gets one"
      else no tally s!"D: digest-only difference {digestOnly}, stale closure admitted {staleGate.isSome} \
        ({staleExports} exports), honest closure admitted {honestGate.isSome} (S must hold)"

    let some ⟨lean4lean, conleche, nanoda, bwrap, sha, arch, leanVersion, lakeVersion⟩ := tools?
      | let t ← tally.get
        IO.println s!"PROOF-FINAL-ROOTS (R, S, D): PASS={t.pass} FAIL={t.fail}"
        return if t.fail == 0 then 0 else 1
    let .record recordPath := mode | return 2
    let rev (dir : String) : IO String := return (← IO.FS.readFile (dir ++ "/rev")).trimAscii.toString

    IO.println "=== E: exports ==="
    -- Every stream carries the producer's proofs of the roots (already in the honest roots'
    -- closure), so a control's stream holds the honest closure and differs from it only in what
    -- the control changes.
    let targets := (rootNames ++ roots.map (·.proof) ++ standardAxioms ++ primitiveTargets ++
      builtinTargets).toArray.map toString
    let rootsFile := tmp / "roots.txt"
    IO.FS.writeFile rootsFile (render (rootNames.map toString))
    -- A stream is written by the toolchain's leanexport, which can panic on a name it cannot
    -- resolve and still exit 0 (so its standard error must be empty), and qualified by
    -- external.sh's own path (`external.sh qualify`: metadata, declaration fidelity against the
    -- exported module, here elaborated in `tmp` or built in the workspace). With `roots`, every
    -- root is a theorem of the stream, which declares only the standard axioms, and the
    -- fidelity comparison's forged-declaration controls run on it.
    let exportModule (module : String) (path : System.FilePath) (roots : Bool := false) : IO Bool := do
      let (code, err) ← toFile "leanexport" (#[module, "--"] ++ targets) path childEnv
      unless code == 0 && err.isEmpty do
        no tally s!"leanexport {module}: exit {code}: {lastLines err}"; return false
      let args := #["scripts/proofs/external.sh", "qualify", module, path.toString] ++
        (if roots then #[rootsFile.toString, "s8:Concrete"] else #["-", "-"])
      let q ← IO.Process.output { cmd := "bash", args, env := #[("PROOF_MODULE_DIR", some tmp.toString)] }
      for l in lines q.stdout do IO.println s!"    {module}: {l.trimAscii}"
      if q.exitCode == 0 then
        ok tally s!"leanexport {module}: {(← path.metadata).byteSize} bytes, qualified by external.sh"
        return true
      no tally s!"leanexport {module}: external.sh qualify exited {q.exitCode}: {lastLines (q.stdout ++ q.stderr)}"
      return false
    let encoded (ns : List Name) : IO (List String) := do
      let file := tmp / "encode.txt"
      let noModules := tmp / "no-modules.txt"
      IO.FS.writeFile file (render (ns.map toString))
      IO.FS.writeFile noModules ""
      let out ← capture "lean" #["--run", "scripts/proofs/export_anchors.lean", file.toString, noModules.toString]
      return (lines out).map fun l => (l.splitOn "\t").getLastD ""
    let rootsPath := tmp / "roots.ndjson"
    let rootsOk ← exportModule "Concrete.FinalRoots" rootsPath (roots := true)
    let rootsEnc ← encoded rootNames
    let refPath := tmp / "reference.ndjson"
    -- The comparator's challenge: only the pinned reference (S) whose stream is Lean's own (E).
    let pinnedRef ← match closure with
      | some c => challenge goldenText c refPath (exportModule "Reference" refPath)
      | none => pure none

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
    -- The comparator replays the solution through `leanchecker --silent --from-export`, which
    -- names no declaration when it refuses. The same kernel is registered as an external kernel
    -- without `--silent` (`diagnosticKernel`): the comparator runs it in the sandbox on the same
    -- export, before its own, and lets its diagnostics through, so a kernel refusal names the
    -- declaration and the obligation it fails.
    let cfg := tmp / "comparator.json"
    IO.FS.writeFile cfg (Json.compress <| Json.mkObj [
      ("challenge_module", "Reference"), ("solution_module", "Concrete.FinalRoots"),
      ("theorem_names", toJson (rootNames.map toString)),
      ("permitted_axioms", toJson (standardAxioms.map toString)),
      ("external_kernels", Json.mkObj [(diagnosticKernel, toJson #["leanchecker", "--from-export"])])])
    let comparator (ch : Challenge goldenText) (solution : Option System.FilePath) : IO Run :=
      timed tmp "lake" (#["comparator", s!"--config={cfg}", s!"--challenge-from-export={ch.stream}"] ++
        (solution.map (fun s => #[s!"--solution-from-export={s}"]) |>.getD #[]))
        (env := #[("COMPARATOR_BWRAP", some bwrap)]) (cwd := root)
    let comparatorOk (r : Run) : Bool :=
      r.code == 0 && has r.out "Your solution is okay!" && !has r.out "Sandbox disabled" &&
        has r.out s!"{diagnosticKernel} kernel accepts the solution" &&
        has r.out "Lean default kernel accepts the solution"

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
    -- The challenge under which the comparator accepts the honest roots' stream (T).
    let mut honestCh : Option (Challenge goldenText) := none
    if let some ch := pinnedRef then
      let p ← comparator ch none
      let pOk := comparatorOk p
      row "comparator" s!"lake comparator ({lakeVersion})" "olean (built beforehand), exported in bwrap" p
        (if pOk then "accepted" else "REFUSED")
      if pOk then ok tally s!"lake comparator accepts the roots against the reference, sandboxed ({p.seconds}s, {p.rssKiB} KiB)"
      else no tally s!"lake comparator (sandboxed): {p.code} {lastLines p.out 5}"
      if rootsOk then
        let t ← comparator ch rootsPath
        if comparatorOk t then honestCh := some ch
        if honestCh.isSome then ok tally "T: the comparator accepts the honest roots' stream given as an export"
        else no tally s!"T: the comparator on the honest roots' stream: {t.code} {lastLines t.out}"
    else no tally "P, T: not run, the reference's stream is not qualified (S, E)"

    IO.println "=== X, Y, W, A: controls ==="
    -- A refusal counts only with its reason and when the same checker accepts the honest roots.
    -- Each counted refusal is kept for the attribution check below.
    let counted ← IO.mkRef (#[] : Array (String × String × Run × Option UInt32 × List String))
    let refuses (control checker : String) (honest : Bool) (r : Run) (code : Option UInt32)
        (reasons : List String) : IO Unit := do
      if !honest then
        no tally s!"{control} {checker}: not judged, the same checker does not accept the honest roots in this run"
      else if refusedFor r code reasons then
        ok tally s!"{control} {checker}: refused ({" / ".intercalate reasons})"
        counted.modify (·.push (control, checker, r, code, reasons))
      else no tally s!"{control} {checker}: expected a refusal with {reasons}, got {r.code}: {lastLines r.out}"
    -- The comparator runs a control only under the challenge it accepted the honest roots under.
    let comparatorRefuses (control : String) (stream : System.FilePath) (reasons : List String) :
        IO Unit := do
      match honestCh with
      | some ch => refuses control "comparator" true (← comparator ch stream) (some 1) reasons
      | none => no tally s!"{control} comparator: not run, it does not accept the honest roots' stream in this run (T)"
    -- A kernel's refusal of the stream at `receiver`, by the comparator's diagnostic run of Lean's
    -- kernel: the statements and axioms compare equal, then the kernel refuses that declaration.
    let kernelRefusal (receiver : String) : List String :=
      [s!"Running {diagnosticKernel} kernel on solution",
       s!"while replaying declaration '{receiver}'", s!"declaration type mismatch, '{receiver}'",
       s!"{diagnosticKernel} kernel rejected the solution", "Lean default kernel rejected the solution"]
    -- A stream given to `swap`: the later of theorems `a` and `b` gets the earlier one's proof, and
    -- the result is the receiver's dotted name, if the swap ran.
    let swapped (label : String) (a b : String) (out : System.FilePath) : IO (Option String) := do
      match (← capture "python3" (inv ++ #["swap", rootsPath.toString, a, b, out.toString])).splitOn " " with
      | [receiver, donor, _, _] =>
        ok tally s!"{label}: the roots' stream with {receiver} given {donor}'s proof"
        return some receiver
      | other => no tally s!"{label}: unexpected swap report {other}"; return none
    let root0 := rootNames.headD .anonymous
    if ← elaborate "CorruptedProof" then
      refuses "X" "leanchecker --fresh" lcOk (← timed tmp "leanchecker" #["--fresh", "CorruptedProof"] childEnv) none
        [s!"declaration type mismatch, '{root0}'"]
      refuses "X" "lean4lean --fresh" l4Ok (← timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "CorruptedProof"] childEnv) none
        [s!"at {root0}: (kernel) declaration type mismatch"]
    if rootsOk then
      let x := tmp / "swapped.ndjson"
      match rootsEnc with
      | a :: b :: _ =>
        if let some receiver ← swapped "X" a b x then
          refuses "X" "con-leche" cOk (← conlecheRun x) (some 1) [s!"type mismatch in theorem {receiver} "]
          -- nanoda names no declaration when an assertion fails (a panic, exit 101): the stream
          -- differs from the one it accepts only in the receiver's proof.
          refuses "X" "nanoda" kOk (← nanodaRun x) (some 101) ["assertion failed: self.def_eq"]
          comparatorRefuses "X" x (kernelRefusal receiver)
      | other => no tally s!"X: the stream control swaps two roots' proofs, there are {other.length} roots"
      -- Y: X's sibling, a kernel refusal at another declaration. The producer's theorems of X's roots
      -- (in every stream, as export targets) swap proofs the same way, so the stream differs from
      -- the honest one only in the later producer theorem's proof, and the roots still check
      -- against the producer's statements. A checker refusing it names that theorem; X's reasons
      -- must not hold for it (attribution), as a kernel refusal anywhere would satisfy reasons
      -- that do not name the receiver.
      let y := tmp / "swapped-producer.ndjson"
      match ← encoded (roots.map (·.proof)) with
      | a :: b :: _ =>
        if let some receiver ← swapped "Y" a b y then
          refuses "Y" "con-leche" cOk (← conlecheRun y) (some 1) [s!"type mismatch in theorem {receiver} "]
          comparatorRefuses "Y" y (kernelRefusal receiver)
      | other => no tally s!"Y: the stream control swaps two producer theorems' proofs, there are {other.length}"
    -- W and A: a qualified stream that Lean's kernel replays (its proofs check against its
    -- statements, so it has no defect a kernel finds), judged only when the honest roots' stream
    -- replays as well (T, and the comparator's own kernel run in P).
    let controlStream (name : String) : IO (Option System.FilePath) := do
      unless ← elaborate name do return none
      let path := tmp / s!"{name}.ndjson"
      unless ← exportModule name path do return none
      let r ← timed tmp "leanchecker" #["--from-export", path.toString]
      if r.code == 0 && has r.out "Lean default kernel accepts the solution" then
        ok tally s!"{name}: Lean's kernel replays its stream: no defect a kernel finds"
        return some path
      no tally s!"{name}: Lean's kernel refuses its stream, a defect other than the targeted one: {lastLines r.out}"
      return none
    if let some w ← controlStream "WeakenedStatement" then
      comparatorRefuses "W" w [s!"Challenge and solution theorem statement do not match: '{root0}'"]
    if let some a ← controlStream "NonstandardAxiom" then
      let axiomName := "Concrete.FinalRootsControl.assumed"
      comparatorRefuses "A" a [s!"Illegal axiom detected: '{axiomName}'"]
      refuses "A" "nanoda" kOk (← nanodaRun a) none [s!"unpermitted axiom \"{axiomName}\""]
      -- con-leche declines a non-standard axiom (exit 2: it does not support them).
      refuses "A" "con-leche" cOk (← conlecheRun a) (some 2) [s!"non-standard axiom ({axiomName})"]

    -- Attribution: no control's reasons hold for another control's refusal by the same checker
    -- (comparator: X, Y, W, A, 12 pairs; con-leche: X, Y, A, 6; nanoda: X, A, 2), each a nonzero
    -- exit for another reason. Y is a kernel refusal at another declaration, so X's and Y's
    -- reasons must name their receivers. nanoda's X refusal names no declaration and would hold
    -- for Y, which nanoda therefore does not run.
    let all ← counted.get
    let pairs := all.toList.flatMap fun (c, k, _, code, reasons) =>
      all.toList.filterMap fun (c', k', r', _, _) =>
        if k == k' && c != c' then some (c, c', k, refusedFor r' code reasons) else none
    let clashes := pairs.filter (·.2.2.2)
    if pairs.length == 20 && clashes.isEmpty then
      ok tally s!"attribution: each control's refusal reasons hold for none of the other {pairs.length} \
        refusals by the same checker"
    else no tally s!"attribution: {pairs.length} cross pairs (20 expected), reasons that also hold for \
      another control's refusal: {clashes.map fun (c, c', k, _) => s!"{c} on {c'} ({k})"}"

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
