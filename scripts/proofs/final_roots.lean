import Concrete.Premises
import Lean.Environment
import Lean.Util.Path

/-!
# EIGHT CHECKERS ON SLICE 0'S FINAL ROOTS, QUALIFIED ON THE LEAN KERNEL ARENA (ROADMAP R-0762)

    lake build ConcreteSpec ConcreteSpecEvidence Concrete
    nix develop .#rootcheck --command lake env lean --run scripts/proofs/final_roots.lean RECORD
    nix develop .#rootcheck --command lake env lean --run scripts/proofs/final_roots.lean --update

Re-checks the final theorem roots (`Concrete/FinalRoots.lean`) and their dependency closure with eight
checkers, each in the form it checks, and writes RECORD: one tab-separated row per checker with the
commit, architecture, checker version, form, wall time and peak RSS, and beside it RECORD with the
extension `arena.tsv`: one row per checker and arena test (Q) with its verdict, Q's judgement of it,
time and peak RSS. Every checker run is limited to `checkerMemory` bytes of address space
(util-linux `prlimit --as`), `arenaMemory` on an arena test. Exit 0 when every check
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
  K  nanoda on the roots' stream, the standard axioms permitted, any other a hard error, its checking
     threads given 256 MiB of stack (`stack_size_bytes`), as the arena's configuration gives them.
  F  kefir on the roots' stream (`IN`), its default axiom policy: it accepts when its report accepts, with code
     `checked`, after checking as many declarations as the stream has declaration records
     (`export_inventory.py count`).
  N  nano-lean's `nl-fast -j 4` on the roots' stream, with an empty settings file (`--config`) and no
     cache (`--no-cache`), so it skips no declaration, and `--axioms` the standard three: it accepts
     when it reports every constant of the stream attempted and none failed.
  V  Tenet's `check --jobs 4` on the roots' stream, with .NET's workstation collector
     (`DOTNET_gcServer=0`; the server collector's reservations exceed the address-space limit): it
     accepts when it reports every declaration record checked, none failed or skipped, and every constant of
     the stream.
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
     `Challenge golden`, which carries the proof that its closure is the golden's text and the
     path that the gate's export returned.

  Q  the arena: every checker runs every test of the Lean Kernel Arena's CI set, rebuilt at the
     pinned release by nix/arena.nix from vendor/lean-kernel-arena (`CONCRETE_ARENA`; each export's
     SHA-256 is checked against the manifest first), in the form the arena gives it, an export:
     leanchecker `--from-export`, lean4lean `--import`, con-leche and Tenet as on the roots, nanoda
     and kefir with every declared axiom permitted and nano-lean without `--axioms` (the tests
     declare axioms of their own; axiom policy is what A tests), and the comparator in its mode
     without a challenge, `lake check --from-export`, in the same sandbox (Lean's kernel replays the
     export, then the axioms are held to the standard three, for which Lake has no setting). Each run
     is limited (`arenaSeconds`: five times the arena's time limit for the test, two minutes where
     it sets none; for an `either` test the arena's limit, one minute where it sets none) and to
     `arenaMemory` of address space, and read by the arena's exit-code protocol (`Verdict`): 0
     accept, counted only with the checker's acceptance line, 1 reject, 2 decline, anything else
     an error; nanoda's nonzero exits but 2 below 128 are rejections and Tenet's 4 a decline, as
     the arena's entries for them read them; lean4lean runs with the arena's settings (its default
     fuel) and its stop at a fuel bound (`lean4leanExhausted`) is no rejection; the comparator's exit
     1 is a rejection only with the kernel's reason and no message from bwrap (a sandbox that fails
     to set up makes Lake report the kernel rejecting the solution), and a policy refusal when its
     kernel accepts the export and its axiom check then refuses an axiom. Q
     judges each verdict (`judge`): wrong when the checker rejects a test the arena prescribes
     `accept` for or exits 0 on one it prescribes `reject` for; incomplete when it declines, refuses
     by its axiom policy (the arena prescribes kernel verdicts, not a policy on axioms), times
     out, exhausts a bound or errs (resource exhaustion included), which cannot make a wrong proof
     pass; tests the arena prescribes no outcome for (`either`) are recorded, not judged. One
     wrong verdict disqualifies a checker; with none it is qualified when it gave at least one
     correct acceptance and one correct rejection, and unexercised otherwise (`standing`). Q
     passes every qualified checker and reports the others; it fails no run by itself.
     Controls, on leanchecker's own verdicts of this Q with one replaced by a real run of
     leanchecker through the same route: a reject test answered by its acceptance of an accept
     test's export disqualifies it, naming that test alone; of the accept tests it accepted, the
     one it took longest on (three seconds at least), run again limited to one second, times out,
     is judged incomplete and leaves it qualified. On the comparator's own verdicts, unless Q finds
     it unexercised: it refuses at least one accept test by its axiom policy, and those verdicts
     read as rejections would disqualify it on exactly those tests.

THE ROOTS' VERDICTS. Each checker's run on the roots (L, 4, C, K, F, N, V, P) is read by the same
protocol, an acceptance needing the completeness its row names: an acceptance counts only when Q
qualifies the checker (its row reads COUNTED, or NOT COUNTED with its standing); a rejection by a
qualified checker fails the run, and by another is reported; a decline, a time-out, an exhausted
bound or an error is no verdict, reported (NO VERDICT), and fails nothing by itself. Every checker
of the original set (`originalCheckers`: leanchecker, lean4lean, con-leche, nanoda, comparator)
that Q does not disqualify must have a counted acceptance, and at least one checker must; the
run reports how many acceptances count.

NEGATIVE CONTROLS, each differing from the honest roots in the one property it targets and run
through every checker that targets it; a refusal counts only with the reason it names, and is
judged only for a checker whose acceptance of the honest roots counts in this run (for a checker
that accepted them without the acceptance counting the control runs and is reported; for one
that did not accept them it does not run):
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
     differs from the accepted one only there: C, N and V refuse it naming the root; P compares
     its statements and axioms equal and its kernel refuses it naming the root and the type
     mismatch; K panics at a failed definitional-equality assertion (exit 101), which names no
     declaration and can only be at the root; F's report rejects with a failed check at a theorem,
     naming no declaration either.
  Y  X's sibling: the producer's theorems of those two roots (export targets of every stream)
     swapped the same way, a kernel refusal at a declaration other than a root. C, N, V and P refuse
     it naming that theorem, as they name X's root. It is there for attribution: reasons that did not name the
     receiver (a kernel refusal anywhere) would hold for both X and Y.
  W  final_roots/WeakenedStatement.lean: the source-to-LCB root states `True ∨ Slice0SourceToLCB`,
     proved by the producer's proof injected. P refuses it naming the root's statement. The
     kernels check proofs against the stated type and do not target statements.
  A  final_roots/NonstandardAxiom.lean: that root proved from an axiom stating it. P, K and N
     refuse the axiom by name; C declines it by name (exit 2: con-leche does not support non-standard
     axioms). L and 4 replay axioms, F's default policy refuses only axioms with a `_native` name
     component and V has no axiom allowlist: none of them targets axiom policy.
     W's and A's streams pass E's metadata and declaration-fidelity checks (the roots-as-theorems,
     axiom-allowlist and F checks are the roots' stream's) and carry the producer's proofs (every
     stream is exported with them as targets); `leanchecker --from-export` must replay each, so
     neither has a defect Lean's kernel finds. Lean's kernel accepts both: neither a weakened
     statement nor an axiom is a kernel error, so no kernel run targets them.
  attribution: no control's refusal reasons, exit code included, hold for another control's
     refusal by the same checker (comparator: X, Y, W, A; con-leche: X, Y, A; nano-lean: X, Y, A;
     nanoda: X, A; Tenet: X, Y), so none of these refusals passes for another of them; every pair
     of counted refusals is tried for every checker whose roots verdict counts (`controlTargets`). nanoda's and
     kefir's X reasons name no declaration and would hold for Y, so they do not run Y: their X
     attribution rests on the stream differing from the accepted one only at the root.
  enforcement: once every control has run, the run fails unless (`controlGaps`) each checker whose
     acceptance of the roots counts refused every control it targets (`controlTargets`), and each
     of X, Y, W and A has a counted refusal by some checker. Only the comparator targets W, so no
     run passes without its counted refusal of the weakened statement, whatever Q says of it.
     Controls, on this run's own outcomes: with the comparator's run on W replaced by its run on
     the honest roots' stream (T, which it accepts), the gaps are W's alone; with the comparator's
     acceptance not counted, as if Q had disqualified it, the gap is W without a counted refusal.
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

/-- A result reported that neither passes nor fails a check: a disqualified or unexercised checker
(Q), a verdict on the roots that does not count, a control not judged for it. -/
def note (msg : String) : IO Unit := IO.println s!"  note {msg}"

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

/-- The address space each run on an arena test may use, 16 GiB, GitHub's runners' memory: Tenet's
run of `perf/magma-list-deep-n36` reaches 12.9 GB of RSS on the arena's machine
(arena.lean-lang.org/results.json), more than `checkerMemory`. A run that needs more is
incomplete (`Judgement.incomplete`), not wrong. -/
def arenaMemory : Nat := 16 * 1024 ^ 3

def requireEnv (name : String) : IO String := do
  match ← IO.getEnv name with
  | some v => if v.isEmpty then throw (IO.userError s!"{name} is empty") else pure v
  | none => throw (IO.userError s!"{name} is not set (run inside `nix develop .#rootcheck`)")

/-- Runs `cmd args` under GNU time (`CONCRETE_GNU_TIME`), which reports the child's wall time and
peak RSS into a file of its own, so the tool's output is untouched, and under `prlimit`, which
limits its address space to `memory` bytes (inherited by every process it starts). With `seconds`,
coreutils `timeout` stops the run after that many seconds (exit 124, `timedOut`). -/
def timed (tmp : System.FilePath) (cmd : String) (args : Array String)
    (env : Array (String × Option String) := #[]) (cwd : Option System.FilePath := none)
    (seconds : Option Nat := none) (memory : Nat := checkerMemory) : IO Run := do
  let time ← requireEnv "CONCRETE_GNU_TIME"
  let report := tmp / "time.txt"
  let stop := match seconds with
    | some n => #["timeout", "--kill-after=10", toString n]
    | none => #[]
  let limited := #["prlimit", s!"--as={memory}", "--"] ++ stop ++ #[cmd] ++ args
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
text), and `challenge` is the one place that builds it, with the path its export returned. -/
structure Challenge (golden : String) where
  private mk ::
  closure : List String
  isPinned : pinned golden closure = true
  stream : System.FilePath

/-- The gate P goes through: exports and qualifies the reference's stream (`exportStream`, returning
the path it wrote, or `none` when it failed) only when its statement closure is pinned (S). The
challenge's stream is the path that export returns: the gate takes no path of its own, so its caller
cannot name another beside the export. With any line or the digest differing, `exportStream` is
never invoked and there is no challenge, so the comparator neither runs nor is recorded. -/
def challenge (golden : String) (closure : List String)
    (exportStream : IO (Option System.FilePath)) : IO (Option (Challenge golden)) :=
  if h : pinned golden closure = true then do
    return (← exportStream).map (⟨closure, h, ·⟩)
  else pure none

/-- A run refused with the given exit code (any nonzero one with `none`), its output naming every
reason. -/
def refusedFor (r : Run) (code : Option UInt32) (reasons : List String) : Bool :=
  r.code != 0 && code.all (· == r.code) && reasons.all (has r.out)

/-! ## The Lean Kernel Arena's tests (Q) -/

/-- One test of the arena's set at the pinned release: a row of nix/arena.nix's manifest, its name,
the outcome the arena prescribes (`accept`, `reject` or `either`), the arena's time limit in
seconds (0 for none) and the SHA-256 of its export. -/
structure ArenaTest where
  name : String
  outcome : String
  limit : Nat
  sha256 : String

def isHexDigest (s : String) : Bool :=
  s.length == 64 && s.toList.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- The manifest's rows: four tab-separated fields each, a known outcome, a natural limit, a
digest, and no name twice. -/
def parseManifest (text : String) : Except String (List ArenaTest) := do
  let tests ← (lines text).mapM fun l => match l.splitOn "\t" with
    | [name, outcome, limit, sha256] =>
      if !["accept", "reject", "either"].contains outcome then throw s!"unknown outcome in: {l}"
      else if !isHexDigest sha256 || name.isEmpty then throw s!"malformed row: {l}"
      else match limit.toNat? with
        | some n => pure { name, outcome, limit := n, sha256 }
        | none => throw s!"malformed limit in: {l}"
    | _ => throw s!"malformed row: {l}"
  let names := tests.map (·.name)
  unless names.eraseDups.length == names.length do throw "a test is listed twice"
  return tests

/-- What a checker did on one export, by the exit-code protocol the arena gives each checker (0
accept, 1 reject, 2 decline, anything else an error; nanoda and Tenet as their arena entries map
them), an acceptance counting only with the checker's own acceptance line, and a stop at the
checker's own resource bound (lean4lean's fuel) `exhausted`. `policyRefused` is no kernel verdict on
the test: the checker's kernel accepted the export and its axiom policy then refused an axiom (the
comparator, whose axiom policy has no setting in the mode Q runs). -/
inductive Verdict
  | accepted
  | rejected
  | declined
  | policyRefused
  | timedOut
  | exhausted
  | error (code : UInt32)
deriving BEq

def Verdict.label : Verdict → String
  | .accepted => "accepted"
  | .rejected => "rejected"
  | .declined => "declined"
  | .policyRefused => "refused by its axiom policy"
  | .timedOut => "timed out"
  | .exhausted => "exhausted its resource bound"
  | .error c => s!"error (exit {c})"

/-- A run `timed` stopped at its limit (124), or killed when it did not stop (137). -/
def timedOut (r : Run) : Bool := r.code == 124 || r.code == 137

/-- The limit Q gives a checker on a test. The arena runs a test without a limit unless it sets
one, which it derives from the official checker's times on its machines. A test it prescribes an
outcome for gets five times the arena's limit, two minutes where it sets none (those tests are
small; Lean's kernel checks each in seconds); an `either` test, recorded and not judged, gets the
arena's limit, one minute where it sets none (some are inputs a checker may not finish). -/
def arenaSeconds (t : ArenaTest) : Nat :=
  if t.outcome == "either" then (if t.limit == 0 then 60 else t.limit)
  else if t.limit == 0 then 120 else 5 * t.limit

/-- Q's judgement of one verdict. `wrong`: the checker rejected a test the arena prescribes
`accept` for, or claimed to accept one it prescribes `reject` for (exit 0, with or without its
acceptance line: the arena's protocol reads exit 0 as acceptance). `incomplete`: no verdict, a
decline, an axiom-policy refusal, a time-out, an exhausted bound or an error (resource exhaustion included), which cannot make
a wrong proof pass. `recorded`: an `either` test, which the arena prescribes no outcome for. -/
inductive Judgement
  | correct
  | wrong
  | incomplete
  | recorded
deriving BEq

def Judgement.label : Judgement → String
  | .correct => "correct"
  | .wrong => "WRONG"
  | .incomplete => "incomplete"
  | .recorded => "recorded"

def judge (t : ArenaTest) (v : Verdict) : Judgement :=
  if t.outcome == "either" then .recorded
  else if (t.outcome == "accept" && v == .accepted) || (t.outcome == "reject" && v == .rejected) then .correct
  else if (t.outcome == "accept" && v == .rejected) ||
      (t.outcome == "reject" && (v == .accepted || v == .error 0)) then .wrong
  else .incomplete

/-- A checker's standing after Q. `disqualified` by one wrong verdict or more (they are listed);
`qualified` with none and at least one correct acceptance and one correct rejection, so Q saw it
give both verdicts; `unexercised` with neither a wrong verdict nor both kinds of correct one (a
checker that runs nothing, a sandbox that cannot start). Only a qualified checker's verdict on
the roots counts. -/
inductive Standing
  | qualified
  | disqualified (wrong : List (ArenaTest × Verdict))
  | unexercised

def Standing.isQualified : Standing → Bool
  | .qualified => true
  | _ => false

def standing (results : List (ArenaTest × Verdict)) : Standing :=
  let wrong := results.filter fun (t, v) => judge t v == .wrong
  let correct (o : String) := results.any fun (t, v) => t.outcome == o && judge t v == .correct
  if !wrong.isEmpty then .disqualified wrong
  else if correct "accept" && correct "reject" then .qualified
  else .unexercised

/-- The checkers of R-0762's original set (owner, 2026-12-09): the run requires each that Q does not
disqualify to have a counted acceptance of the roots. A checker added since counts when it
accepts, and its decline, time-out or error on the roots (no verdict) fails nothing by itself. -/
def originalCheckers : List String := ["leanchecker", "lean4lean", "con-leche", "nanoda", "comparator"]

/-- The controls each checker is run on (X, Y, W, A), by the name Q knows it by: the attribution
check expects, for every checker whose roots verdict counts, each of its counted refusals tried
against each of its other ones. -/
def controlTargets : List (String × List String) :=
  [("leanchecker", ["X"]), ("lean4lean", ["X"]), ("con-leche", ["X", "Y", "A"]), ("nanoda", ["X", "A"]),
   ("comparator", ["X", "Y", "W", "A"]), ("kefir", ["X"]), ("nano-lean", ["X", "Y", "A"]),
   ("Tenet", ["X", "Y"])]

/-- One control's run for a checker whose acceptance of the roots counts, with the exit code and the
reasons its refusal must give. -/
structure ControlOutcome where
  control : String
  checker : String
  run : Run
  code : Option UInt32
  reasons : List String

def ControlOutcome.refused (o : ControlOutcome) : Bool := refusedFor o.run o.code o.reasons

/-- What the controls' outcomes leave unenforced, for the checkers whose acceptance of the roots
counts: `(c, some k)` when the counted checker `k` has no refusal of a control `c` it targets, and
`(c, none)` when no counted checker refused `c`. The run fails unless there is none. The second
kind does not depend on Q: a control only one checker targets (W, the comparator's) is required
even when that checker's verdict does not count. -/
def controlGaps (counted : List String) (outcomes : List ControlOutcome) : List (String × Option String) :=
  let refusedBy (c k : String) := outcomes.any fun o => o.control == c && o.checker == k && o.refused
  let targeted := controlTargets.filter (counted.contains ·.1)
  targeted.flatMap (fun (k, cs) => (cs.filter (!refusedBy · k)).map (·, some k)) ++
    ((controlTargets.flatMap (·.2)).eraseDups.filter fun c => !targeted.any fun (k, _) => refusedBy c k).map (·, none)

/-- lean4lean's stop at one of its fuel bounds (`Lean4Lean.FuelConfig`, the arena's defaults): its
last line is the uncaught kernel exception `deterministic timeout` or `deep recursion detected`
at a declaration. Its exit code is a rejection's, but it is a resource bound, not a verdict. -/
def lean4leanExhausted (out : String) : Bool :=
  match (lines out).getLast? with
  | some l => l.startsWith "uncaught exception: at " &&
      (l.endsWith ": (kernel) deterministic timeout" ||
       l.endsWith ": (kernel) deep recursion detected, use `set_option maxRecDepth <num>` to increase the limit")
  | none => false

/-- A checker as Q runs it: its name and its run of one export, limited to `seconds`, read as a
verdict. -/
structure ArenaChecker where
  name : String
  run : System.FilePath → Nat → IO Run
  verdict : Run → Verdict

/-- kefir's report, its one JSON line on standard output: the outcome (`accept`, `reject` or
`decline`), its diagnostic code and the number of declarations it checked. -/
def kefirReport (out : String) : Option (String × String × Nat) := do
  let line ← (lines out).find? (·.startsWith "{\"protocol\":\"kefir-result-1\"")
  let j ← (Json.parse line).toOption
  let outcome ← (j.getObjValAs? String "outcome").toOption
  let code ← (j.getObjValAs? String "code").toOption
  let checked ← (j.getObjValAs? String "checked_declarations").toOption >>= String.toNat?
  return (outcome, code, checked)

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
  kefir : String
  nanolean : String
  tenet : String
  arena : String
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
           kefir := ← requireEnv "CONCRETE_KEFIR"
           nanolean := ← requireEnv "CONCRETE_NANOLEAN"
           tenet := ← requireEnv "CONCRETE_TENET"
           arena := ← requireEnv "CONCRETE_ARENA"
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
      let probePath := tmp / "probe.ndjson"
      let probe : IO (Option System.FilePath) := do exports.modify (· + 1); pure (some probePath)
      let staleGate ← challenge goldenText stale probe
      let staleExports ← exports.get
      let honestGate ← challenge goldenText computed probe
      let honestStream := honestGate.map (·.stream)
      if sOk && digestOnly && staleGate.isNone && staleExports == 0 && honestStream == some probePath &&
          (← exports.get) == 1 then
        ok tally "D: a stale digest over the golden's rows gets no challenge exported, and the honest closure gets one, on the stream its export returned"
      else no tally s!"D: digest-only difference {digestOnly}, stale closure admitted {staleGate.isSome} \
        ({staleExports} exports), the honest closure's stream {honestStream} (S must hold)"

    let some ⟨lean4lean, conleche, nanoda, kefir, nanolean, tenet, arena, bwrap, sha, arch, leanVersion,
        lakeVersion⟩ := tools?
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
    -- fidelity comparison's forged-declaration controls run on it. Returns `path` when both hold.
    let exportModule (module : String) (path : System.FilePath) (roots : Bool := false) :
        IO (Option System.FilePath) := do
      let (code, err) ← toFile "leanexport" (#[module, "--"] ++ targets) path childEnv
      unless code == 0 && err.isEmpty do
        no tally s!"leanexport {module}: exit {code}: {lastLines err}"; return none
      let args := #["scripts/proofs/external.sh", "qualify", module, path.toString] ++
        (if roots then #[rootsFile.toString, "s8:Concrete"] else #["-", "-"])
      let q ← IO.Process.output { cmd := "bash", args, env := #[("PROOF_MODULE_DIR", some tmp.toString)] }
      for l in lines q.stdout do IO.println s!"    {module}: {l.trimAscii}"
      if q.exitCode == 0 then
        ok tally s!"leanexport {module}: {(← path.metadata).byteSize} bytes, qualified by external.sh"
        return some path
      no tally s!"leanexport {module}: external.sh qualify exited {q.exitCode}: {lastLines (q.stdout ++ q.stderr)}"
      return none
    let encoded (ns : List Name) : IO (List String) := do
      let file := tmp / "encode.txt"
      let noModules := tmp / "no-modules.txt"
      IO.FS.writeFile file (render (ns.map toString))
      IO.FS.writeFile noModules ""
      let out ← capture "lean" #["--run", "scripts/proofs/export_anchors.lean", file.toString, noModules.toString]
      return (lines out).map fun l => (l.splitOn "\t").getLastD ""
    let rootsPath := tmp / "roots.ndjson"
    let rootsOk := (← exportModule "Concrete.FinalRoots" rootsPath (roots := true)).isSome
    let rootsEnc ← encoded rootNames
    -- The comparator's challenge: only the pinned reference (S) whose stream is Lean's own (E).
    let pinnedRef ← match closure with
      | some c => challenge goldenText c (exportModule "Reference" (tmp / "reference.ndjson"))
      | none => pure none

    let record ← IO.mkRef (#[] : Array String)
    let row (checker version form : String) (r : Run) (verdict : String) : IO Unit :=
      record.modify (·.push s!"{sha}\t{arch}\t{checker}\t{version}\t{form}\t{r.seconds}\t{r.rssKiB}\t{verdict}")
    -- nanoda reads its configuration from a file. On the roots and the controls it permits only
    -- the standard axioms, any other a hard error; on the arena's tests (Q, `allAxioms`) every
    -- declared axiom, as the arena runs it, since the tests declare axioms of their own.
    let nanodaRun (stream : System.FilePath) (allAxioms : Bool := false) (seconds : Option Nat := none)
        (memory := checkerMemory) : IO Run := do
      let cfg := tmp / "nanoda.json"
      -- nanoda refuses `unsafe_permit_all_axioms` beside `unpermitted_axiom_hard_error`, which
      -- defaults to true, so the arena's configuration sets the latter false, as the arena does.
      let policy : List (String × Json) := if allAxioms then
          [("unsafe_permit_all_axioms", toJson true), ("unpermitted_axiom_hard_error", toJson false)] else
        [("permitted_axioms", toJson (standardAxioms.map toString)), ("unpermitted_axiom_hard_error", toJson true)]
      IO.FS.writeFile cfg (Json.compress <| Json.mkObj ([("export_file_path", toJson stream.toString)] ++
        policy ++ [("nat_extension", toJson true), ("string_extension", toJson true),
        ("num_threads", toJson (4 : Nat)), ("stack_size_bytes", toJson (268435456 : Nat)),
        ("print_axioms", toJson false), ("print_success_message", toJson true)]))
      timed tmp (nanoda ++ "/bin/nanoda_bin") #[cfg.toString] (seconds := seconds) (memory := memory)
    let conlecheRun (stream : System.FilePath) (seconds : Option Nat := none) (memory := checkerMemory) : IO Run :=
      timed tmp (conleche ++ "/bin/con-leche") #["--verified", "--jobs=1", stream.toString] (seconds := seconds)
        (memory := memory)
    -- kefir reads the file `IN` names and writes one JSON report on standard output. Its default
    -- axiom policy refuses only axioms with a `_native` name component; Q admits every declared
    -- axiom, as the arena runs it.
    let kefirRun (stream : System.FilePath) (allAxioms : Bool := false) (seconds : Option Nat := none)
        (memory := checkerMemory) : IO Run :=
      timed tmp (kefir ++ "/bin/kefir") (if allAxioms then #["--axiom-policy=allow-all-declared-axioms"] else #[])
        (env := #[("IN", some stream.toString)]) (seconds := seconds) (memory := memory)
    -- nano-lean's `nl-fast` reads `nano-lean.toml` from the working directory unless `--config`
    -- names a settings file, and records accepted declarations in a cache it would skip next time;
    -- the run names an empty settings file and disables the cache, so it checks every declaration
    -- of the stream. On the roots and controls `--axioms` refuses any axiom but the standard three.
    let nlConfig := tmp / "nano-lean.toml"
    IO.FS.writeFile nlConfig ""
    let nanoleanRun (stream : System.FilePath) (allAxioms : Bool := false) (seconds : Option Nat := none)
        (memory := checkerMemory) : IO Run :=
      timed tmp (nanolean ++ "/bin/nl-fast") (#["--config", nlConfig.toString, "--no-cache", "-j", "4"] ++
        (if allAxioms then #[] else #["--axioms", ",".intercalate (standardAxioms.map toString)]) ++
        #[stream.toString]) (seconds := seconds) (memory := memory)
    -- Tenet ships with .NET's server collector, which reserves hundreds of gigabytes of address
    -- space; under `checkerMemory`'s address-space limit it dies by SIGSEGV on tests it checks
    -- unlimited. `DOTNET_gcServer=0` selects the workstation collector, a runtime setting that
    -- leaves what Tenet checks unchanged.
    let tenetRun (stream : System.FilePath) (seconds : Option Nat := none) (memory := checkerMemory) : IO Run :=
      timed tmp (tenet ++ "/bin/tenet") #["check", stream.toString, "--jobs", "4"]
        (env := #[("DOTNET_gcServer", some "0")]) (seconds := seconds) (memory := memory)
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

    IO.println "=== Q: the Lean Kernel Arena's tests ==="
    -- Every checker runs every test of the arena's set at the pinned release, in the form the
    -- arena gives it (an export), with every declared axiom permitted where the checker has such a
    -- setting: the tests declare axioms of their own, and axiom policy is what A tests. Q
    -- disqualifies a checker by a wrong verdict alone (`judge`, `standing`); its verdict on the
    -- roots counts only when it is qualified.
    let manifest ← IO.ofExcept ((parseManifest (← IO.FS.readFile s!"{arena}/manifest.tsv")).mapError IO.userError)
    let testPath (t : ArenaTest) : System.FilePath := s!"{arena}/tests/{t.name}.ndjson"
    for t in manifest do
      let d := (← capture "sha256sum" #[(testPath t).toString]).splitOn " " |>.headD ""
      unless d == t.sha256 do throw (IO.userError s!"arena test {t.name}: SHA-256 {d}, the manifest records {t.sha256}")
    let count (o : String) := (manifest.filter (·.outcome == o)).length
    IO.println s!"  {manifest.length} tests (accept {count "accept"}, reject {count "reject"}, either {count "either"}), \
      lean-kernel-arena {← rev arena}"
    -- The arena's exit-code protocol: 0 accept (counted only with the checker's acceptance line),
    -- `rejects` reject, `declines` decline, `exhausts` the checker's own resource bound, anything
    -- else an error.
    let byCode (r : Run) (accepts : Bool) (rejects : UInt32 → Bool := (· == 1))
        (declines : UInt32 → Bool := (· == 2)) (exhausts : Bool := false) : Verdict :=
      if timedOut r then .timedOut
      else if r.code == 0 then (if accepts then .accepted else .error 0)
      else if exhausts then .exhausted
      else if rejects r.code then .rejected
      else if declines r.code then .declined
      else .error r.code
    let leancheckerVerdict (r : Run) : Verdict := byCode r (has r.out "Lean default kernel accepts the solution")
    -- lean4lean as the arena runs it: `--import`, its fuel at the defaults (the arena's
    -- checkers/lean4lean.yaml passes no `--config`); a stop at a fuel bound is `exhausted`.
    let lean4leanVerdict (r : Run) : Verdict :=
      byCode r ((lines r.out).any fun l => l.startsWith "checked " && l.endsWith " declarations")
        (exhausts := r.code == 1 && lean4leanExhausted r.out)
    let nanodaVerdict (accepts : Run → Bool) (r : Run) : Verdict :=
      -- The arena's nanoda entry reads every nonzero exit but 2 as a rejection, its panics (exit
      -- 101) included, as X does; a death by signal (an exit above 128: a stack overflow, an
      -- aborted allocation) is an error here.
      byCode r (accepts r) (rejects := fun c => c != 2 && c < 128)
    let arenaCheckers : List ArenaChecker := [
      ⟨"leanchecker", fun f s => timed tmp "leanchecker" #["--from-export", f.toString] (seconds := s)
          (memory := arenaMemory), leancheckerVerdict⟩,
      ⟨"lean4lean", fun f s => timed tmp (lean4lean ++ "/bin/lean4lean") #["--import", f.toString] (seconds := s)
          (memory := arenaMemory), lean4leanVerdict⟩,
      ⟨"con-leche", fun f s => conlecheRun f s arenaMemory, fun r => byCode r (has r.out "con-leche: accepted ")⟩,
      ⟨"nanoda", fun f s => nanodaRun f (allAxioms := true) (seconds := s) (memory := arenaMemory),
        nanodaVerdict (has ·.out " declarations with no errors")⟩,
      -- The comparator's mode without a challenge, `lake check --from-export`: in the same sandbox,
      -- Lean's kernel replays the export, and once it accepts, the axioms are held to the standard
      -- three (Lake has no setting for others). The kernel's refusal is a rejection, with no
      -- message from bwrap: a sandbox that fails to set up makes the kernel run exit 1, which Lake
      -- reports as the kernel rejecting the solution, and is an error here. The axiom check's
      -- refusal, after the kernel's acceptance, is `policyRefused`.
      ⟨"comparator", fun f s => timed tmp "lake" #["check", s!"--from-export={f}"]
          (env := #[("COMPARATOR_BWRAP", some bwrap)]) (cwd := root) (seconds := s) (memory := arenaMemory),
        fun r =>
          let kernelAccepts := has r.out "Lean default kernel accepts the solution"
          if r.code == 1 && kernelAccepts && has r.out "error: Axiom '" && has r.out "' is not permitted; it is used by '" then
            .policyRefused
          else byCode r (kernelAccepts && !has r.out "Sandbox disabled")
            (rejects := fun c => c == 1 && !has r.out "bwrap:" && has r.out "kernel rejected the solution")⟩,
      ⟨"kefir", fun f s => kefirRun f (allAxioms := true) (seconds := s) (memory := arenaMemory),
        fun r => byCode r ((kefirReport r.out).any (·.1 == "accept"))⟩,
      ⟨"nano-lean", fun f s => nanoleanRun f (allAxioms := true) (seconds := s) (memory := arenaMemory),
        fun r => byCode r (has r.out " attempted, 0 failures,")⟩,
      -- Tenet exits 4 when it declines (the arena's entry maps it to 2).
      ⟨"Tenet", fun f s => tenetRun f s arenaMemory, fun r => byCode r (has r.out "OK: ") (declines := (· == 4))⟩]
    -- Q's verdict and judgement on every test, by checker, written beside the record as each run
    -- ends, so a run stopped part way still leaves the verdicts it reached.
    let arenaPath := recordPath.withExtension "arena.tsv"
    IO.FS.writeFile arenaPath "sha\tarch\tchecker\ttest\toutcome\tverdict\tjudgement\tseconds\tpeak_rss_kib\n"
    let arenaRuns ← IO.mkRef 0
    let mut standings : List (String × Standing) := []
    let mut leancheckerResults : List (ArenaTest × Verdict × Run) := []
    let mut comparatorVerdicts : List (ArenaTest × Verdict) := []
    let tests (rs : List (ArenaTest × Verdict)) : String := ", ".intercalate (rs.map fun (t, v) => s!"{t.name} ({t.outcome}, {v.label})")
    for c in arenaCheckers do
      let mut results : Array (ArenaTest × Verdict × Run) := #[]
      for t in manifest do
        let r ← c.run (testPath t) (arenaSeconds t)
        let v := c.verdict r
        results := results.push (t, v, r)
        IO.FS.withFile arenaPath .append fun h =>
          h.putStrLn s!"{sha}\t{arch}\t{c.name}\t{t.name}\t{t.outcome}\t{v.label}\t{(judge t v).label}\t{r.seconds}\t{r.rssKiB}"
        arenaRuns.modify (· + 1)
      if c.name == "leanchecker" then leancheckerResults := results.toList
      let verdicts := results.toList.map fun (t, v, _) => (t, v)
      if c.name == "comparator" then comparatorVerdicts := verdicts
      let of (j : Judgement) := verdicts.filter fun (t, v) => judge t v == j
      let incomplete := of .incomplete
      let recorded := of .recorded
      let summary := s!"{(of .correct).length} correct, {(of .wrong).length} wrong, {incomplete.length} incomplete \
        ({tests (incomplete.take 6)}{if incomplete.length > 6 then ", ..." else ""}); either (recorded): \
        {(recorded.filter (·.2 == .accepted)).length} accepted, {(recorded.filter (·.2 == .rejected)).length} rejected, \
        {(recorded.filter fun (_, v) => v != .accepted && v != .rejected).length} other"
      let st := standing verdicts
      standings := standings ++ [(c.name, st)]
      match st with
      | .qualified => ok tally s!"Q {c.name}: qualified: {summary}"
      | .disqualified wrong =>
        note s!"Q {c.name}: DISQUALIFIED by {wrong.length} wrong verdicts ({tests wrong}); {summary}"
      | .unexercised =>
        note s!"Q {c.name}: unexercised, no wrong verdict but not both a correct acceptance and a correct rejection; {summary}"
    -- Q's controls, on leanchecker's own runs of this Q with one test's verdict replaced by a real
    -- run of leanchecker through the same route. A wrong verdict: a reject test answered by
    -- leanchecker's run of an accept test's export (it accepts) disqualifies, naming that test
    -- alone. An incomplete one: of the accept tests leanchecker accepted, the one it took longest
    -- on, run again limited to one second (it times out, so the replacement changes its verdict),
    -- is judged incomplete and leaves leanchecker qualified.
    let base := leancheckerResults.map fun (t, v, _) => (t, v)
    let replaced (t : ArenaTest) (v : Verdict) := base.map fun (u, w) => if u.name == t.name then (u, v) else (u, w)
    let wholeSeconds (r : Run) : Nat := ((r.seconds.splitOn ".").headD "").toNat?.getD 0
    match standing base, manifest.find? (·.outcome == "accept"), manifest.find? (·.outcome == "reject") with
    | .qualified, some good, some bad =>
      let w := leancheckerVerdict (← timed tmp "leanchecker" #["--from-export", (testPath good).toString]
        (seconds := arenaSeconds bad) (memory := arenaMemory))
      match standing (replaced bad w) with
      | .disqualified [(t, v)] =>
        if t.name == bad.name && v == .accepted then
          ok tally s!"Q: leanchecker with {bad.name} answered by its acceptance of {good.name}'s export is disqualified, naming that test alone"
        else no tally s!"Q: the wrong-verdict control disqualifies on {t.name} ({v.label}), not on {bad.name}"
      | _ => no tally s!"Q: leanchecker with {bad.name} answered by its run of {good.name} ({w.label}) is not disqualified on that test alone"
      let slowest := leancheckerResults.filter (fun (t, v, _) => t.outcome == "accept" && v == .accepted) |>.foldl (init := none)
        fun acc (t, _, r) => match acc with
          | some (_, best) => if wholeSeconds r > best then some (t, wholeSeconds r) else acc
          | none => some (t, wholeSeconds r)
      match slowest with
      | some (slow, secs) =>
        let v := leancheckerVerdict (← timed tmp "leanchecker" #["--from-export", (testPath slow).toString]
          (seconds := some 1) (memory := arenaMemory))
        let incomplete := (replaced slow v).filter fun (t, v) => judge t v == .incomplete
        let before := base.filter fun (t, v) => judge t v == .incomplete
        let added := incomplete.filter fun (t, _) => !before.any (·.1.name == t.name)
        if secs ≥ 3 && v == .timedOut && added.map (·.1.name) == [slow.name] &&
            (standing (replaced slow v)).isQualified then
          ok tally s!"Q: leanchecker with {slow.name} (accepted in {secs}s in Q) timed out at one second stays qualified, that test alone newly incomplete"
        else no tally s!"Q: the time-out control: {slow.name} (accepted in {secs}s in Q) at one second gave {v.label}, \
          judged {(judge slow v).label}; newly incomplete {added.map (·.1.name)}; \
          qualified {(standing (replaced slow v)).isQualified}"
      | none => no tally "Q: leanchecker accepted no accept test for the time-out control"
    | _, _, _ => no tally "Q: the controls need leanchecker qualified and an accept and a reject test"
    -- The comparator's axiom policy is not its kernel's verdict: its policy refusals of accept tests
    -- (the arena has such tests, so there is at least one) are judged incomplete, and only reading
    -- them as rejections would disqualify it, on exactly those tests.
    let policy := comparatorVerdicts.filter fun (t, v) => t.outcome == "accept" && v == .policyRefused
    let asRejections := comparatorVerdicts.map fun (t, v) => (t, if v == .policyRefused then .rejected else v)
    match standing comparatorVerdicts, standing asRejections with
    | .unexercised, _ => note "Q: the comparator is unexercised, so its axiom-policy control does not run"
    | .qualified, .disqualified wrong =>
      if !policy.isEmpty && wrong.map (·.1.name) == policy.map (·.1.name) &&
          policy.all fun (t, v) => judge t v == .incomplete then
        ok tally s!"Q: the comparator's axiom-policy refusals of accept tests ({tests policy}) are incomplete; \
          read as rejections they alone would disqualify it"
      else no tally s!"Q: the comparator's axiom-policy refusals of accept tests ({tests policy}) are not the \
        tests that disqualify it read as rejections ({tests wrong})"
    | _, _ => no tally s!"Q: the comparator is disqualified, or refuses no accept test by its axiom policy ({tests policy})"
    let standingOf (checker : String) : Standing := ((standings.find? (·.1 == checker)).map (·.2)).getD .unexercised

    -- A checker's verdict on the roots (L, 4, C, K, F, N, V, P): an acceptance, which counts only
    -- when Q qualifies the checker; a rejection, which fails the run when it does; or no verdict (a
    -- decline, a time-out, an exhausted bound, an error), reported, which fails nothing by itself.
    -- After P, every checker of `originalCheckers` that Q does not disqualify must have a counted
    -- acceptance.
    let rootsVerdicts ← IO.mkRef (#[] : Array (String × Verdict))
    let countedAccept (checker : String) : IO Bool := do
      return (standingOf checker).isQualified &&
        (← rootsVerdicts.get).any fun (k, v) => k == checker && v == .accepted
    let rootsRow (checker version form : String) (r : Run) (v : Verdict) (detail : String) : IO Unit := do
      rootsVerdicts.modify (·.push (checker, v))
      let st := standingOf checker
      let standingText := match st with
        | .qualified => "qualified on the arena"
        | .disqualified wrong => s!"DISQUALIFIED on the arena ({wrong.length} wrong verdicts)"
        | .unexercised => "unexercised on the arena"
      let (verdict, line) := match v with
        | .accepted => if st.isQualified then (s!"accepted ({detail}); COUNTED", s!"{checker} accepts the roots: {detail}")
          else (s!"accepted ({detail}); NOT COUNTED: {standingText}", s!"{checker} accepts the roots ({detail}); NOT COUNTED: {standingText}")
        | .rejected => (s!"REJECTED ({detail}); {standingText}", s!"{checker} rejects the roots: {detail}; {standingText}")
        | other => (s!"NO VERDICT: {other.label} ({detail})", s!"{checker}: no verdict on the roots, {other.label} ({detail})")
      row checker version form r verdict
      let timing := s!"({r.seconds}s, {r.rssKiB} KiB)"
      match v with
      | .accepted => if st.isQualified then ok tally s!"{line} {timing}" else note s!"{line} {timing}"
      | .rejected => if st.isQualified then no tally s!"{line} {timing}" else note s!"{line} {timing}"
      | _ => note s!"{line} {timing}"

    IO.println "=== L, 4: the .olean closure ==="
    let lc ← timed tmp "leanchecker" #["--fresh", "Concrete.FinalRoots"] childEnv
    rootsRow "leanchecker" leanVersion "olean --fresh" lc
      (byCode lc (!has lc.out "found a problem")) s!"Concrete.FinalRoots, exit {lc.code}"
    let l4 ← timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "Concrete.FinalRoots"] childEnv
    let l4Checked := (l4.out.splitOn "\n").find? (·.startsWith "checked ") |>.getD ""
    rootsRow "lean4lean" s!"digama0/lean4lean {← rev lean4lean}" "olean --fresh" l4
      (byCode l4 (!l4Checked.isEmpty && !has l4.out "found a problem")
        (exhausts := l4.code == 1 && lean4leanExhausted l4.out))
      (if l4Checked.isEmpty then s!"exit {l4.code}: {lastLines l4.out}" else l4Checked)

    IO.println "=== C, K, F, N, V: the stream ==="
    if rootsOk then
      let c ← conlecheRun rootsPath
      let cLine := (c.out.splitOn "\n").find? (·.startsWith "con-leche: accepted ") |>.getD ""
      rootsRow "con-leche" s!"leanprover/con-leche {← rev conleche}" "ndjson --verified --jobs=1" c
        (byCode c (cLine.endsWith " declarations (--verified)"))
        (if cLine.isEmpty then s!"exit {c.code}: {lastLines c.out}" else cLine)
      let k ← nanodaRun rootsPath
      let kLine := (k.out.splitOn "\n").find? (·.startsWith "Checked ") |>.getD ""
      rootsRow "nanoda" s!"ammkrn/nanoda_lib {← rev nanoda}" "ndjson, standard axioms" k
        (nanodaVerdict (fun _ => kLine.endsWith " declarations with no errors") k)
        (if kLine.isEmpty then s!"exit {k.code}: {lastLines k.out}" else kLine)
      -- F, N and V each report how much of the stream they checked; an acceptance needs all of
      -- it: the stream's declaration records and constants, counted by export_inventory.py.
      let (records, constants) ← match (← capture "python3" (inv ++ #["count", rootsPath.toString])).splitOn " " with
        | [a, b] => match a.toNat?, b.toNat? with
          | some a, some b => pure (a, b)
          | _, _ => throw (IO.userError s!"export_inventory.py count: {a} {b}")
        | other => throw (IO.userError s!"export_inventory.py count: {other}")
      let f ← kefirRun rootsPath
      let fReport := kefirReport f.out
      rootsRow "kefir" s!"DmitryKorolev/kefir {← rev kefir}" "ndjson" f
        (byCode f (fReport == some ("accept", "checked", records)))
        (match fReport with
          | some (o, code, n) => s!"{o} ({code}) after {n} of {records} declarations"
          | none => s!"exit {f.code}, no report: {lastLines f.out}")
      let n ← nanoleanRun rootsPath
      let nLine := s!": {constants} attempted, 0 failures,"
      rootsRow "nano-lean" s!"sdiehl/nano-lean {← rev nanolean}" "ndjson, standard axioms" n
        (byCode n (has n.out nLine))
        (if has n.out nLine then s!"{constants} constants checked" else s!"exit {n.code}: {lastLines n.out}")
      let v ← tenetRun rootsPath
      let vLine := s!"OK: {records} checked, 0 failed, 0 skipped, {constants} constants,"
      rootsRow "Tenet" s!"keithadler/tenet {← rev tenet}" "ndjson --jobs 4" v
        (byCode v (has v.out vLine) (declines := (· == 4)))
        (if has v.out vLine then s!"{records} declarations, {constants} constants checked" else s!"exit {v.code}: {lastLines v.out}")
    else no tally "C, K, F, N, V: not run, the roots' stream is not qualified (E)"

    IO.println "=== P, T: comparator, sandboxed ==="
    -- The challenge under which the comparator accepts the honest roots' stream (T).
    let mut honestCh : Option (Challenge goldenText) := none
    let mut honestRun : Option Run := none
    if let some ch := pinnedRef then
      let p ← comparator ch none
      rootsRow "comparator" s!"lake comparator ({lakeVersion})" "olean (built beforehand), exported in bwrap" p
        (byCode p (comparatorOk p) (rejects := fun c => c == 1 && !has p.out "bwrap:" &&
          (has p.out "kernel rejected the solution" || has p.out "Illegal axiom detected: '" ||
           has p.out "theorem statement do not match: '" ||
           has p.out "Const does not match between challenge and target '")))
        s!"against the pinned reference, exit {p.code}: {lastLines p.out}"
      if rootsOk then
        let t ← comparator ch rootsPath
        if comparatorOk t then
          honestCh := some ch
          honestRun := some t
        let msg := if honestCh.isSome then "T: the comparator accepts the honest roots' stream given as an export"
          else s!"T: the comparator on the honest roots' stream: {t.code} {lastLines t.out}"
        if ← countedAccept "comparator" then (if honestCh.isSome then ok tally msg else no tally msg)
        else note s!"{msg} (the comparator's verdict on the roots does not count)"
    else no tally "P, T: not run, the reference's stream is not qualified (S, E)"

    IO.println "=== the roots' verdicts ==="
    -- Every checker of the original set that Q does not disqualify must have a counted acceptance;
    -- the others are reported.
    let verdicts ← rootsVerdicts.get
    let names := arenaCheckers.map (·.name)
    let countedNames ← names.filterM countedAccept
    let required := originalCheckers.filter fun k => match standingOf k with
      | .disqualified _ => false
      | _ => true
    for k in required do
      unless countedNames.contains k do
        let v := ((verdicts.find? (·.1 == k)).map (·.2.label)).getD "not run"
        no tally s!"{k}: a member of the original set not disqualified by Q, without a counted acceptance \
          of the roots (Q: {if (standingOf k).isQualified then "qualified" else "unexercised"}; roots: {v})"
    let others := names.filter (!countedNames.contains ·)
    let summary := s!"counted acceptances {countedNames.length} of {names.length}: {countedNames}; required (the original \
      set less those Q disqualifies): {required}; not counted: {others.map fun k =>
        s!"{k} ({((verdicts.find? (·.1 == k)).map (·.2.label)).getD "not run"})"}"
    if !countedNames.isEmpty && required.all countedNames.contains then ok tally s!"roots: {summary}"
    else no tally s!"roots: {summary}"

    IO.println "=== X, Y, W, A: controls ==="
    -- A control is judged for a checker whose acceptance of the honest roots counts (Q qualified it
    -- and it accepted them in this run): a refusal counts only with its reason. For a checker that
    -- accepted the roots without the acceptance counting it is run and reported; for one that did
    -- not accept them it is not run. Each judged run is kept for the enforcement and attribution
    -- checks below.
    let judged ← IO.mkRef (#[] : Array ControlOutcome)
    let refuses (control checker label : String) (run : IO Run) (code : Option UInt32)
        (reasons : List String) : IO Unit := do
      unless (← rootsVerdicts.get).any fun (k, v) => k == checker && v == .accepted do
        note s!"{control} {label}: not run, {checker} does not accept the honest roots in this run"
        return
      let r ← run
      let outcome : ControlOutcome := { control, checker, run := r, code, reasons }
      let refused := outcome.refused
      if ← countedAccept checker then
        judged.modify (·.push outcome)
        if refused then ok tally s!"{control} {label}: refused ({" / ".intercalate reasons})"
        else no tally s!"{control} {label}: expected a refusal with {reasons}, got {r.code}: {lastLines r.out}"
      else note s!"{control} {label}: {if refused then "refused with" else "NOT refused with"} {reasons} \
        (exit {r.code}); {checker}'s verdict on the roots does not count"
    -- The comparator runs a control only under the challenge it accepted the honest roots under.
    let comparatorRefuses (control : String) (stream : System.FilePath) (reasons : List String) :
        IO Unit := do
      match honestCh with
      | some ch => refuses control "comparator" "comparator" (comparator ch stream) (some 1) reasons
      | none =>
        let msg := s!"{control} comparator: not run, it does not accept the honest roots' stream in this run (T)"
        if ← countedAccept "comparator" then no tally msg else note msg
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
      refuses "X" "leanchecker" "leanchecker --fresh" (timed tmp "leanchecker" #["--fresh", "CorruptedProof"] childEnv) none
        [s!"declaration type mismatch, '{root0}'"]
      refuses "X" "lean4lean" "lean4lean --fresh" (timed tmp (lean4lean ++ "/bin/lean4lean") #["--fresh", "CorruptedProof"] childEnv) none
        [s!"at {root0}: (kernel) declaration type mismatch"]
    if rootsOk then
      let x := tmp / "swapped.ndjson"
      match rootsEnc with
      | a :: b :: _ =>
        if let some receiver ← swapped "X" a b x then
          refuses "X" "con-leche" "con-leche" (conlecheRun x) (some 1) [s!"type mismatch in theorem {receiver} "]
          -- nanoda names no declaration when an assertion fails (a panic, exit 101): the stream
          -- differs from the one it accepts only in the receiver's proof.
          refuses "X" "nanoda" "nanoda" (nanodaRun x) (some 101) ["assertion failed: self.def_eq"]
          comparatorRefuses "X" x (kernelRefusal receiver)
          -- kefir's report names no declaration either; it rejects with a failed check at a theorem.
          refuses "X" "kefir" "kefir" (kefirRun x) (some 1)
            ["\"outcome\":\"reject\"", "\"code\":\"checking.failed\"", "\"declaration_kind\":\"thm\""]
          refuses "X" "nano-lean" "nano-lean" (nanoleanRun x) (some 1) [s!"{receiver} rejected: declaration type mismatch"]
          refuses "X" "Tenet" "Tenet" (tenetRun x) (some 1) [s!"declaration type mismatch for '{receiver}'"]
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
          refuses "Y" "con-leche" "con-leche" (conlecheRun y) (some 1) [s!"type mismatch in theorem {receiver} "]
          comparatorRefuses "Y" y (kernelRefusal receiver)
          refuses "Y" "nano-lean" "nano-lean" (nanoleanRun y) (some 1) [s!"{receiver} rejected: declaration type mismatch"]
          refuses "Y" "Tenet" "Tenet" (tenetRun y) (some 1) [s!"declaration type mismatch for '{receiver}'"]
      | other => no tally s!"Y: the stream control swaps two producer theorems' proofs, there are {other.length}"
    -- W and A: a qualified stream that Lean's kernel replays (its proofs check against its
    -- statements, so it has no defect a kernel finds), judged only when the honest roots' stream
    -- replays as well (T, and the comparator's own kernel run in P).
    let controlStream (name : String) : IO (Option System.FilePath) := do
      unless ← elaborate name do return none
      let some path ← exportModule name (tmp / s!"{name}.ndjson") | return none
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
      refuses "A" "nanoda" "nanoda" (nanodaRun a) none [s!"unpermitted axiom \"{axiomName}\""]
      -- con-leche declines a non-standard axiom (exit 2: it does not support them).
      refuses "A" "con-leche" "con-leche" (conlecheRun a) (some 2) [s!"non-standard axiom ({axiomName})"]
      refuses "A" "nano-lean" "nano-lean" (nanoleanRun a) (some 1) [s!"axiom {axiomName} is not permitted"]

    -- Enforcement: every counted checker refused each control it targets, and each control has a
    -- counted refusal, whatever Q made of the checkers that target it (`controlGaps`).
    let outcomes := (← judged.get).toList
    let showGaps (gs : List (String × Option String)) : String := ", ".intercalate (gs.map fun
      | (c, some k) => s!"{c} by {k}"
      | (c, none) => s!"{c} by any checker whose acceptance counts")
    let gaps := controlGaps countedNames outcomes
    if gaps.isEmpty then
      ok tally "controls: every checker whose acceptance counts refuses each control it targets, and each of X, Y, W, A has a counted refusal"
    else no tally s!"controls: not refused: {showGaps gaps}"
    -- Its controls, on this run's outcomes. W failing: the comparator's run on W is replaced by its
    -- run on the honest roots' stream (T), which it accepts. W not counted: the comparator's
    -- acceptance is dropped, as Q's disqualification would, with every outcome kept.
    match honestRun with
    | some t =>
      let wAccepted := outcomes.map fun o => if o.control == "W" && o.checker == "comparator" then { o with run := t } else o
      let failed := controlGaps countedNames wAccepted
      if gaps.isEmpty && failed == [("W", some "comparator"), ("W", none)] then
        ok tally "controls: with W answered by the comparator's acceptance of the honest roots' stream the run would fail, for W alone"
      else no tally s!"controls: with W answered by the comparator's acceptance of the honest roots' stream the gaps are [{showGaps failed}] (the run's own: [{showGaps gaps}])"
      let uncounted := controlGaps (countedNames.filter (· != "comparator")) outcomes
      if gaps.isEmpty && uncounted == [("W", none)] then
        ok tally "controls: with the comparator's acceptance not counted the run would fail, for W alone"
      else no tally s!"controls: with the comparator's acceptance not counted the gaps are [{showGaps uncounted}] (the run's own: [{showGaps gaps}])"
    | none => no tally "controls: the enforcement's controls need the comparator's acceptance of the honest roots' stream (T)"

    -- Attribution: no control's reasons hold for another control's refusal by the same checker,
    -- each a nonzero exit for another reason, for every checker whose roots verdict counts: each
    -- of its counted refusals against each of its others (`controlTargets`; with all eight
    -- counted, comparator X, Y, W, A, 12 pairs; con-leche and nano-lean X, Y, A, 6 each; nanoda X,
    -- A, 2; Tenet X, Y, 2: 28). Y is a kernel refusal at another declaration, so X's and Y's
    -- reasons must name their receivers. nanoda's and kefir's X refusals name no declaration and
    -- would hold for Y, which they therefore do not run.
    let refusals := outcomes.filter (·.refused)
    let pairs := refusals.flatMap fun o => refusals.filterMap fun o' =>
      if o.checker == o'.checker && o.control != o'.control then
        some (o.control, o'.control, o.checker, refusedFor o'.run o.code o.reasons) else none
    let clashes := pairs.filter (·.2.2.2)
    let expected := (← controlTargets.filterM fun (k, _) => countedAccept k).foldl
      (fun acc (_, cs) => acc + cs.length * (cs.length - 1)) 0
    if pairs.length == expected && clashes.isEmpty then
      ok tally s!"attribution: each control's refusal reasons hold for none of the other {pairs.length} \
        refusals by the same checker"
    else no tally s!"attribution: {pairs.length} cross pairs ({expected} expected from the checkers whose \
      roots verdicts count), reasons that also hold for another control's refusal: \
      {clashes.map fun (c, c', k, _) => s!"{c} on {c'} ({k})"}"

    let header := "sha\tarch\tchecker\tversion\tform\tseconds\tpeak_rss_kib\tverdict"
    let text := "\n".intercalate (header :: (← record.get).toList) ++ "\n"
    IO.FS.writeFile recordPath text
    IO.println s!"=== record ({recordPath}) ===\n{text}"
    IO.println s!"=== arena record ({arenaPath}): {← arenaRuns.get} runs ==="
    let t ← tally.get
    IO.println s!"PROOF-FINAL-ROOTS: PASS={t.pass} FAIL={t.fail}"
    return if t.fail == 0 then 0 else 1
  catch e =>
    IO.eprintln s!"error: PROOF-FINAL-ROOTS could not run: {e}"
    return 2
  finally
    IO.FS.removeDirAll tmp
