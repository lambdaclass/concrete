import Concrete.Stages
import Concrete.Driver.Registry
import Concrete.Backend.LCB
import Concrete.Backend.LCBWordLemmas
import Concrete.Backend.LLVM
import Concrete.SSA
import Concrete.Memory.Evaluate
import Concrete.BIR.Evaluate

/-!
Emitter for the manifest-driven test gate (`scripts/checks/compiler/tests.sh`). PROVISIONAL.

`lake env lean --run scripts/checks/compiler/slice0_bir.lean list` prints the hand-written BIR examples;
`... emit NAME DIR TARGET EXPECT...` takes the expectation from `tests/manifest.tsv` and checks the
example in Lean (well formed; its BIR run gives that outcome; LCB's own evaluator on the adapted
body returns the same result word; a trap site's kind is the expected kind) and writes
`DIR/llvm.ll` (body + runtime entry), `DIR/lcb_body.s` (the adapted body, assembled by LCB in
process for TARGET: `x86_64-linux`, `aarch64-linux` or `aarch64-macos`), `DIR/lcb_rt.ssa` (the
runtime entry as QBE text, for LCB's command line), `DIR/lcb_body.ssa` (a debug dump only), and the
observation the executables must show: `DIR/status` (the exit status) and `DIR/stderr` (the exact
bytes on descriptor 2; descriptor 1 must stay empty).

`... source PATH FILE DIR TARGET EXPECT...` checks a source fixture through the registered run;
for an exit expectation this includes the Memory carrier of that run, evaluated by
`Concrete.Memory.Evaluate.evaluate` (sound for `Interfaces.Memory.Execution`).
`... control-memory-oracle PATH FILE TARGET STATUS` checks that the Memory comparison rejects a
different expectation and a carrier returning a different literal.

For an exit or trap expectation the source check also runs the BIR oracle on the BIR carrier of
the same registered run (`Driver.carriers`): the carrier is `BIR.WF` (`Driver.carriers_bir_wf`),
its evaluation by `Concrete.BIR.Evaluate.evaluate` (sound for `Interfaces.BIR.Execution`) must
give the expected outcome on the checked and unchecked routes, and its result word must be the
word LCB's evaluator returns on the same run's body.
`... control-bir-oracle PATH FILE TARGET ROUTE EXPECT...` checks that the BIR oracle rejects a
different expectation, a carrier returning a different literal, and a different LCB word.
`... control-comment-offsets TARGET` checks that a comment moving the trap origin leaves the
registered unchecked run's link inputs and runtime input unchanged, and that each run's BIR
carrier gives exactly the specified overflow observation and the slot-0 trap word.
`... control-mixed-residual TARGET` checks mixed discharged and residual sites at the
registered after-admission chain: the undischarged addition keeps its origin at residual slot 0
in the BIR carrier and both trap tables, and traps there.
`... control-pinned-bir TARGET` pins the exact registered BIR of the checked answer and the
unchecked overflow program (`birShape`).

A source fixture also writes its run's BIR carrier (`birText`), LCB source function, LCB jobs
and rendered LCB body, which `slice0_repro.sh` compares across two independent builds.

Two controls exercise the gate itself: `... loop DIR TARGET` emits a well-formed BIR body that
never returns (`DIR/status` is `incomplete`), and `... invalid DIR TARGET` emits a body returning a
word that encodes nothing, which the runtime must refuse (`Runtime.invalidLine`, then abort).
-/

open Concrete.BIR Concrete.Backend

-- The source and candidate agree on the complete checked-add site entry.
private def sumSource (a b : Nat) : Concrete.Memory.Program :=
  ⟨[⟨⟨⟨0⟩, Concrete.Memory.u8Layout⟩,
    .add (.lit a) (.lit b) ⟨⟨0⟩, ⟨59, 64, 3, 12, ⟨0⟩⟩⟩ none⟩], .var ⟨0⟩⟩

private def sumPath := "tests/slice0/sum.con"
private def sumWitness : Concrete.SSA.Witness := [[⟨0⟩]]
private def correspondenceError : Except Concrete.Refusal Program :=
  .error (.internal "SSA correspondence check failed")

example : Concrete.SSA.validate sumPath (sumSource 20 22) Examples.answer sumWitness =
    .ok Examples.answer := by cbv

-- A different return value and a site with the right kind but wrong provenance are refused.
example : Concrete.SSA.validate sumPath { sumSource 20 22 with result := .lit 41 }
    Examples.answer sumWitness = correspondenceError := by cbv

example : Concrete.SSA.validate "other.con" (sumSource 20 22) Examples.answer sumWitness =
    correspondenceError := by cbv

-- Every parameter/argument pair needs its witness slot, and every emitted block is consumed.
example : Concrete.SSA.validate sumPath (sumSource 20 22) Examples.answer [[]] =
    correspondenceError := by cbv

example : Concrete.SSA.validate sumPath (sumSource 20 22)
    { Examples.answer with blocks := Examples.answer.blocks ++ [⟨[], [], .ret (.imm .u8 42)⟩] }
    sumWitness = correspondenceError := by cbv

example : Concrete.SSA.validate sumPath (sumSource 20 22)
    { Examples.answer with sites := [] } sumWitness = correspondenceError := by cbv

-- Even a continuation the closed input cannot reach must return the checked operand.
private def brokenContinuation : Program :=
  let candidate := Examples.checkedSum 200 56
  { candidate with blocks := candidate.blocks.take 2 ++ [⟨[(2, .int .u8)], [], .ret (.imm .u8 0)⟩] }

example : run brokenContinuation 4 = .trapped 0 := by cbv

example : Concrete.SSA.validate sumPath (sumSource 200 56)
    brokenContinuation sumWitness = correspondenceError := by cbv

private def twoSlots : Concrete.Memory.Program :=
  let sum := sumSource 20 22
  { sum with stores := sum.stores ++ [⟨⟨⟨1⟩, Concrete.Memory.u8Layout⟩,
      .add (.lit 2) (.lit 3) ⟨⟨1⟩, ⟨65, 70, 4, 3, ⟨0⟩⟩⟩ none⟩] }

example :
    (match Concrete.SSA.lower sumPath twoSlots with
     | .ok bir => run bir (bir.blocks.length + 1)
     | .error _ => .stuck) = .exited 42 := by cbv

-- The second success edge carries the new result before the earlier slot.
example :
    (do
      let bir ← Concrete.SSA.lower sumPath twoSlots
      Concrete.SSA.validate sumPath twoSlots bir [[⟨0⟩], [⟨0⟩, ⟨1⟩]]) =
    correspondenceError := by cbv

inductive Expectation where
  | exit (status : Nat) (stderr : ByteArray)
  | trap (kind : String) (index : Nat) (stderr : ByteArray)

def Expectation.stderr : Expectation → ByteArray
  | .exit _ bytes | .trap _ _ bytes => bytes

def hexDigit (c : Char) : Option Nat :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
  else none

def decodeStderr (text : String) : Option ByteArray :=
  if text == "-" then some ByteArray.empty
  else if text.isEmpty then none
  else go text.toList ByteArray.empty
where
  go : List Char → ByteArray → Option ByteArray
    | [], bytes => some bytes
    | hi :: lo :: rest, bytes => do
      let value := 16 * (← hexDigit hi) + (← hexDigit lo)
      go rest (bytes.push (UInt8.ofNat value))
    | _, _ => none

def parseExpectation : List String → Option Expectation
  | ["exit", status, stderr] => do
    let n ← status.toNat?
    if n ≤ 255 then return .exit n (← decodeStderr stderr) else none
  | ["trap", kind, site, stderr] => do
    let bytes ← decodeStderr stderr
    if bytes.isEmpty then none else return .trap kind (← site.toNat?) bytes
  | _ => none

def writeExpectedBytes (dir : System.FilePath) (status : String) (stderr : ByteArray) : IO Unit := do
  IO.FS.writeFile (dir / "status") (status ++ "\n")
  IO.FS.writeBinFile (dir / "stderr") stderr

def writeExpected (dir : System.FilePath) (status stderr : String) : IO Unit :=
  writeExpectedBytes dir status stderr.toUTF8

-- Retire the old fixture label together with the 4(e) observation interface.
def fixtureTrapKind : ConcreteSpec.Trap → String
  | .arithmeticOverflow => "arithmeticOverflow"

-- For planted fixture controls, these exit codes distinguish a rejected observation from a
-- schema error, compilation failure, timeout or harness failure.
def checkObservation (expected : Expectation) (got : Outcome) (sites : SiteTable) :
    Except UInt32 Nat :=
  match expected, got with
  | .exit status stderr, .exited actual => do
    if status != actual then throw 10
    unless stderr.isEmpty do throw 16
    return status
  | .trap kind expectedIndex stderr, .trapped index => do
    if index != expectedIndex then throw 11
    let some entry := sites[index]? | .error 10
    if fixtureTrapKind entry.kind != kind then throw 12
    if (Runtime.trapLine entry ++ "\n").toUTF8.data != stderr.data then throw 16
    return 134
  | _, _ => .error 10

def lcbProfileStatus (job : LeanCompilerBackend.Verified.FunctionJob)
    (defaultCode : UInt32) : UInt32 :=
  match LeanCompilerBackend.Verified.validateJob job with
  | .error (.admission (.unsupported _))
  | .error (.admission (.unsupportedHighMultiplyWidth ..))
  | .error (.unsupported _) | .error (.unsupportedTarget _) => 17
  | _ => defaultCode

/-- Write the LCB leg: the body assembled in process, the runtime entry as QBE text. -/
def writeLcb (dir : System.FilePath) (target : LCB.Target)
    (emitted : LeanCompilerBackend.Verified.Source.Function × SiteTable) : IO Bool := do
  let (f, sites) := emitted
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "lcb_source.txt") (reprStr f ++ "\n")
  let job := LCB.job f
  IO.FS.writeFile (dir / "lcb_job.txt") (reprStr job ++ "\n")
  -- On every host, LCB's verified first path (the `aarch64-macos` target) must admit the body.
  if let .error msg := LCB.assemble .aarch64Macos f then
    IO.eprintln s!"{dir}: LCB first path: {msg.message}"; return false
  match LCB.assemble target f with
  | .error msg => IO.eprintln s!"{dir}: LCB: {msg.message}"; return false
  | .ok asm =>
    IO.FS.writeFile (dir / "lcb_body.s") asm
    IO.FS.writeFile (dir / "lcb_rt.ssa") (Runtime.qbe sites)
    IO.FS.writeFile (dir / "lcb_body.ssa") (LCB.render f)
    return true

def writeBackends (dir : System.FilePath) (target : LCB.Target) (p : Program) (llvm : String)
    (emitted : LeanCompilerBackend.Verified.Source.Function × SiteTable) : IO Bool := do
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "bir.txt") (reprStr p ++ "\n")
  IO.FS.writeFile (dir / "llvm.ll") llvm
  writeLcb dir target emitted

def emitArtifact (name : String) (p : Program) (llvm : String)
    (emitted : LeanCompilerBackend.Verified.Source.Function × SiteTable) (dir : System.FilePath)
    (expectation : List String) (target : LCB.Target) : IO UInt32 := do
  let some expected := parseExpectation expectation
    | IO.eprintln s!"{name}: invalid BIR expectation; use exit STATUS STDERR or trap KIND BIR_INDEX STDERR"; return 2
  unless wf p do IO.eprintln s!"{name}: not well formed"; return 1
  let got := run p 1000
  let (f, tbl) := emitted
  let observation := checkObservation expected got tbl
  let .ok status := observation | do
    IO.eprintln s!"{name}: expectation mismatch for BIR outcome {repr got}"
    return match observation with | .error code => code | .ok _ => 1
  let some word := encode got | IO.eprintln s!"{name}: no result word"; return 1
  match LCB.evalBody f 100000 with
  | some w =>
    unless w == word do
      IO.eprintln s!"{name}: LCB's evaluator returns {w}, BIR's result word is {word}"; return 1
  | none => IO.eprintln s!"{name}: LCB's evaluator does not return"; return 1
  unless ← writeBackends dir target p llvm (f, tbl) do
    return lcbProfileStatus (LCB.job f) 1
  writeExpectedBytes dir (toString status) expected.stderr
  return 0

-- A well-formed BIR program can contain an unreachable cycle. LCB admission
-- rejects it even though the adapter can represent it.
private def unreachableCycle : Program :=
  { blocks := [
      { params := [], insts := [], term := .ret (.imm .u8 42) },
      { params := [], insts := [], term := .br 2 [] },
      { params := [], insts := [], term := .br 1 [] }],
    sites := [] }

example : WF unreachableCycle := by decide

private def checkBackendProfile : IO UInt32 := do
  let checks := [
    ("aarch64-macos", (LCB.artifact .aarch64Macos unreachableCycle).map fun _ => ()),
    ("aarch64-linux", (LCB.artifact .aarch64Linux unreachableCycle).map fun _ => ()),
    ("x86_64-linux", (LCB.artifact .x86_64Linux unreachableCycle).map fun _ => ())]
  for (stage, result) in checks do
    match result with
    | .ok _ =>
      IO.eprintln s!"{stage}: unreachable cycle passed LCB admission"
      return 1
    | .error e =>
      unless e.exitCode == 2 && e.code == "BACKEND-PROFILE" &&
          e.message == "incomplete (LCB backend: unreachable blocks)" do
        IO.eprintln s!"{stage}: expected BACKEND-PROFILE (2), got {e.code} ({e.exitCode}): {e.message}"
        return 1
  IO.println "ok   LCB admission: BACKEND-PROFILE (2) across all targets"
  for (op, name) in [(LeanCompilerBackend.Verified.Source.Binary.mulHighUnsigned, "mulHighUnsigned"),
      (.mulHighSigned, "mulHighSigned")] do
    let body (width : LeanCompilerBackend.Width) : LeanCompilerBackend.Verified.Source.Function :=
      { resultWidth := width, parameters := #[width, width], valueWidths := #[width, width, width]
        blocks := #[{ phis := #[], terminator := .ret (.local 2)
                      instructions := #[{ destination := 2, width
                                          operation := .binary op (.local 0) (.local 1) }] }] }
    for target in [LCB.Target.x86_64Linux, .aarch64Linux, .aarch64Macos] do
      match LCB.assemble target (body .word) with
      | .error (.backendProfile "LCB" _) => pure ()
      | _ =>
        IO.eprintln s!"{name}: expected BACKEND-PROFILE (2) for word-width high multiply"
        return 1
    for target in [LCB.Target.x86_64Linux, .aarch64Linux] do
      match LCB.assemble target (body .long) with
      | .ok _ =>
        IO.eprintln s!"{name}: Linux compatibility reification emitted assembly"
        return 1
      | .error e =>
        unless e.exitCode == 2 && e.code == "BACKEND-PROFILE" &&
            e.message == s!"incomplete (LCB backend: compatibility reification does not support {name})" do
          IO.eprintln s!"{name}: expected BACKEND-PROFILE (2), got {e.code} ({e.exitCode}): {e.message}"
          return 1
  IO.println "ok   LCB high multiplies: word width refused on all targets, long width refused on Linux"
  return 0

def emitProgram (name : String) (p : Program) (dir : System.FilePath)
    (expectation : List String) (target : LCB.Target) : IO UInt32 := do
  match LCB.emit p with
  | .error (.backendProfile ..) => return 17
  | .error msg => IO.eprintln s!"{name}: adapter: {msg.message}"; return 1
  | .ok emitted => emitArtifact name p (LLVM.module p) emitted dir expectation target

def emit (name : String) (dir : System.FilePath) (expectation : List String)
    (target : LCB.Target) : IO UInt32 := do
  let some (_, p) := Examples.all.find? (·.1 == name)
    | IO.eprintln s!"unknown example {name}"; return 2
  emitProgram name p dir expectation target

def pendingRefusalMatches (kind : String) (refusal : Concrete.Refusal) : Bool :=
  match kind with
  | "syntax" => refusal.code == "SYNTAX"
  | "unsupported_form" => refusal.code == "SLICE-0"
  | "checker" => refusal.code == "CORE-CHECK"
  | _ => false

open ConcreteSpec.Surface0 renaming Span → SourceSpan

structure RefusalExpectation where
  kind : String
  rule : String
  revision : Nat
  primary : SourceSpan
  related : List (String × SourceSpan)

def parseOrigin (fileId : ConcreteSpec.Core.FileId) (text : String) : Option SourceSpan := do
  let [start, stop, line, column] := text.splitOn ":" | none
  let span : SourceSpan := ⟨← start.toNat?, ← stop.toNat?, ← line.toNat?, ← column.toNat?, fileId⟩
  if span.start ≤ span.stop && span.line > 0 && span.column > 0 then some span else none

def parseRefusal (fileId : ConcreteSpec.Core.FileId) (kind rule primary related : String) : Option RefusalExpectation := do
  let [name, revision] := rule.splitOn "@" | none
  let origins ← if related == "-" then some [] else
    (related.splitOn ",").mapM fun item => do
      let [label, location] := item.splitOn "=" | none
      return (label, ← parseOrigin fileId location)
  let rev ← revision.toNat?
  if rev == 0 || (origins.map Prod.fst).eraseDups.length != origins.length then none
  else return ⟨kind, name, rev, ← parseOrigin fileId primary, origins⟩

private abbrev LCBOut (target : LCB.Target) :=
  Concrete.Interfaces.LCBInput (Concrete.Driver.productionProfile .lcb target)

private abbrev LLVMOut (target : LCB.Target) :=
  Concrete.Interfaces.LLVMInput (Concrete.Driver.productionProfile .llvm target)

/-- The registered LCB output of `route` on the pipeline `concrete build` runs (`Driver.build`
on the checked route), with its refusal map. -/
private def registeredLCB (route : Concrete.Interfaces.Route) (target : LCB.Target)
    (src : ConcreteSpec.StageInterface.Source) : Except Concrete.Refusal (LCBOut target) :=
  (Concrete.Driver.run (Concrete.Driver.production (Concrete.Driver.productionProfile .lcb target))
    route src).mapError (Concrete.Driver.Failure.toRefusal .lcb)

private def registeredLLVM (route : Concrete.Interfaces.Route) (target : LCB.Target)
    (src : ConcreteSpec.StageInterface.Source) : Except Concrete.Refusal (LLVMOut target) :=
  (Concrete.Driver.run (Concrete.Driver.production (Concrete.Driver.productionProfile .llvm target))
    route src).mapError (Concrete.Driver.Failure.toRefusal .llvm)

private abbrev LCBCarriers (target : LCB.Target) :=
  Concrete.Driver.Carriers ConcreteSpec.StageInterface.slice0 (Concrete.Driver.productionProfile .lcb target)

/-- Every carrier of the same registered LCB run: `Driver.carriers`, whose final output is the
run's output (`Driver.carriers_output`), so its refusals are `registeredLCB`'s. -/
private def registeredLCBCarriers (route : Concrete.Interfaces.Route) (target : LCB.Target)
    (src : ConcreteSpec.StageInterface.Source) : Except Concrete.Refusal (LCBCarriers target) :=
  (Concrete.Driver.carriers (Concrete.Driver.production (Concrete.Driver.productionProfile .lcb target))
    route src).mapError (Concrete.Driver.Failure.toRefusal .lcb)

private def registeredTrapKind : ConcreteSpec.Core.TrapKind → String
  | .overflow => "arithmeticOverflow"
  | k => k.name

def checkSourceRefusal (input : Concrete.Stages.Input) (target : LCB.Target)
    (expected : RefusalExpectation) (actual : Concrete.Refusal) :
    IO UInt32 := do
  let .source cause := actual | return 13
  let kindMatches := match expected.kind, cause with
    | "reserved_binder", .surface (.reservedBinder ..)
    | "unreachable_statement", .surface (.unreachable _)
    | "integer_suffix", .surface (.integerSuffix _)
    | "unexpected_token", .parser .unexpectedToken _
    | "non_decimal_literal", .parser .nonDecimal _
    | "outside_production", .parser .outsideProduction _ => true
    | _, _ => false
  unless kindMatches do return 13
  if expected.kind == "unreachable_statement" then
    let .ok ast := Concrete.Parse.parseForDriver input.stageSource | return 13
    let .error (.unreachable span) := ConcreteSpec.Surface0.checkBody ast.body | return 13
    unless span == expected.primary do
      IO.eprintln s!"{input.path}: spec reports {repr span}, fixture expects {repr expected.primary}"
      return 14
  let name := if expected.rule == "STMT-14" then ``ConcreteSpec.Core.Slice0Rules.ReachableBody
    else Lean.Name.str `ConcreteSpec.Core.Slice0Rules expected.rule
  unless (actual.diagnosticAt ⟨name, expected.revision⟩).isSome do return 13
  let .error unchecked := registeredLCB .unchecked target input.stageSource | return 13
  if unchecked != actual then return 18
  if cause.primary.surface != expected.primary ||
      cause.related.map (fun (label, span) => (label.text, span.surface)) != expected.related then return 14
  return 0

/-- The step bound of a BIR evaluation; a fixture needs a few steps per binding. -/
private def birFuel : Nat := 100000

/-- The BIR oracle on a registered run's BIR carrier (`Driver.carriers`). The carrier is well
formed (`Driver.carriers_bir_wf`: every successful production run's BIR carrier is `BIR.WF`).
Its evaluation by `BIR.Evaluate.evaluate` is an execution of `Interfaces.BIR.Execution` with that
observation (`BIR.Evaluate.evaluate_sound`), which must be the expected one: 10 for another
observation, 11 for another trap slot, 12 for another trap kind, 16 for other stderr bytes. Its
result word (`BIR.Evaluate.resultWord`) must be `word`, the LCB evaluator's word on the same
run's body (1 otherwise). -/
def checkBIR {profile : Concrete.Interfaces.Profile} (path : String)
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile)
    (expected : Expectation) (word : BitVec 32) : IO UInt32 := do
  let observation ← match Concrete.BIR.Evaluate.evaluate bir birFuel with
    | .ok observation => pure observation
    | .error refusal => IO.eprintln s!"{path}: BIR evaluator refused: {repr refusal}"; return 1
  match expected, observation with
  | .exit status stderr, .returned actual bytes =>
    if status != actual.toNat then
      IO.eprintln s!"{path}: BIR execution returned {actual}, expected {status}"; return 10
    unless stderr.isEmpty && bytes.isEmpty do return 16
  | .trap kind index stderr, .trapped _ actualKind site bytes =>
    let some slot := Concrete.BIR.Evaluate.trapSlot bir actualKind site
      | IO.eprintln s!"{path}: BIR trap site names no unique trap-table entry"; return 10
    if slot != index then
      IO.eprintln s!"{path}: BIR trapped at slot {slot}, expected {index}"; return 11
    if registeredTrapKind actualKind != kind then return 12
    unless bytes.data == stderr.data do return 16
  | _, _ => IO.eprintln s!"{path}: BIR execution observed another outcome"; return 10
  unless Concrete.BIR.Evaluate.resultWord bir observation == some word do
    IO.eprintln s!"{path}: LCB's evaluator returns {word}, BIR's result word is {Concrete.BIR.Evaluate.resultWord bir observation}"
    return 1
  return 0

/-! ### Canonical text of a registered BIR carrier

The registered BIR carrier has no `Repr` (its operation family is an index). This rendering
spells every field the carrier's semantics and later stages read, in order, so that two
independent builds can be compared byte for byte (`repro_compare.py`). -/

section BIRText
open Concrete.Interfaces

deriving instance Repr for ConcreteSpec.StageInterface.EarlyTy
deriving instance Repr for ConcreteSpec.StageInterface.Operator

private abbrev STy := (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Ty
private abbrev SLang := sliceLoweringLanguage ConcreteSpec.StageInterface.slice0

private def tyText (t : STy) : String := @reprStr ConcreteSpec.StageInterface.EarlyTy _ t

private def placeText {ty : STy} (p : Place STy ty) : String :=
  s!"%{p.root.id}{(p.path.map reprStr)}"

private def readText {ty : STy} : SSARead STy SLang.literal ty → String
  | .value v => s!"v{v.id}"
  | .literal l => s!"lit{l.encoding}"

private def destText {ty : STy} : SSADest STy ty → String
  | .reg v => s!"v{v.id}"
  | .place p => placeText p

private def argsText {tys : List STy} : Args (SSARead STy SLang.literal) tys → List String
  | .nil => []
  | .cons a rest => readText a :: argsText rest

private def checkText (c : OperationCheck) : String :=
  s!"check {c.discriminator} {reprStr c.trap} " ++
    match c.disposition with
    | .residual => "residual"
    | .discharged => "discharged"

private def instText : SSAInst SLang → String
  | .op (opcode := o) (types := ts) (ty := t) dst _ args checks addresses =>
    s!"op {reprStr o} {ts.map tyText} -> {tyText t} {destText dst} {argsText args} " ++
      s!"{checks.map checkText} {addresses.map (fun a => s!"{tyText a.1}:{placeText a.2}")}"
  | .addWithOverflow t dst flag l r =>
    s!"addWithOverflow {reprStr t} {destText dst} {destText flag} {readText l} {readText r}"
  | .destructure (ty := ty) src bindings =>
    let source := match src with
      | .register v => s!"v{v.id}"
      | .materialized p => placeText p
    s!"destructure {tyText ty} {source} " ++
      s!"{bindings.map (fun (f, d) => s!"{reprStr f}={tyText d.1}:{destText d.2}")}"
  | .assign (ty := ty) dst src => s!"assign {tyText ty} {placeText dst} {readText src}"
  | .beginLifetime p => s!"beginLifetime %{p.id}"
  | .endLifetime p => s!"endLifetime %{p.id}"
  | .call callee dst args checks =>
    s!"call {reprStr callee} {dst.map (fun d => s!"{tyText d.1}:{destText d.2}")} " ++
      s!"{args.map (fun a => s!"{tyText a.1}:{readText a.2}")} {checks.map checkText}"

private def syntheticText : SyntheticInst SLang → String
  | .transfer dests args =>
    s!"transfer {dests.map (fun d => s!"{tyText d.1}:{placeText d.2}")} " ++
      s!"{args.map (fun a => s!"{tyText a.1}:{readText a.2}")}"
  | .load mode (ty := ty) dst src => s!"load {reprStr mode} {tyText ty} v{dst.id} {placeText src}"

private def opText : SSAOp SLang → String
  | .located origin i => s!"{reprStr origin} {instText i}"
  | .synthetic site i => s!"{reprStr site} {syntheticText i}"

private def edgeText (e : CFGEdge (Sigma (SSARead STy SLang.literal))) : String :=
  s!"b{e.target.id}{e.arguments.map (fun a => s!"{tyText a.1}:{readText a.2}")}"

private def termText : BIRTerm (Sigma (SSARead STy SLang.literal)) (SSARead STy SLang.literal SLang.bool) → String
  | .jump e => s!"jump {edgeText e}"
  | .branch c y n => s!"branch {readText c} {edgeText y} {edgeText n}"
  | .ret v => s!"ret {v.map (fun a => s!"{tyText a.1}:{readText a.2}")}"
  | .trap entry => s!"trap {entry.index}"

/-- The canonical text of a registered BIR carrier: entry, signatures, every function's local
types and blocks (parameters, located or synthetic operations, terminator, boundary origins),
layouts, the trap table, mutable locals, declarations and the project's file paths. -/
def birText {profile : Concrete.Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) : String :=
  let fns := List.map (fun (fn, locals, graph) =>
    s!"fn {reprStr fn} locals {List.map (fun (p, t) => s!"%{p.id}:{tyText t}") locals} entry b{graph.entry.id}\n" ++
      String.join (graph.blocks.toList.map fun b =>
        s!"  b{b.id.id}{b.params.map (fun p => s!"{tyText p.1}:v{p.2.id}")}\n" ++
          String.join (b.body.map (s!"    {opText ·}\n")) ++
          s!"    {termText b.ending}\n    boundary {b.boundaryOrigins.map reprStr}\n")) bir.functions
  s!"entry {reprStr bir.entry}\n" ++
    s!"signatures {List.map (fun (f, sig) => s!"{reprStr f}:{sig.parameters.map tyText}->{sig.result.map tyText}") bir.signatures}\n" ++
    String.join fns ++
    s!"layouts {reprStr bir.layouts}\n" ++
    s!"sites {bir.sites.toList.map (fun e => s!"{reprStr e.kind} {reprStr e.origin}")}\n" ++
    s!"mutableLocals {List.map (fun (f, (ps : List ConcreteSpec.Core.PlaceId)) => s!"{reprStr f}:{ps.map ConcreteSpec.Core.PlaceId.id}") bir.mutableLocals}\n" ++
    s!"declarations {List.map (fun d => reprStr d.1) bir.declarations}\n" ++
    s!"project {bir.project.entries.toList.map (fun f => f.path.render.text)}\n"

/-- The instruction shape of a registered BIR carrier: per block, its parameters, its
operations without origins (located or synthetic) and its terminator, then the trap table's
kinds and operator line and column. Origins are compared separately where they matter. -/
def birShape {profile : Concrete.Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) : List String :=
  (List.map (fun (_, _, graph) => graph.blocks.toList.map fun b =>
      s!"b{b.id.id}{b.params.map (fun p => s!"v{p.2.id}")}: " ++
        String.intercalate "; " (b.body.map fun
          | .located _ i => instText i
          | .synthetic _ i => syntheticText i) ++
        s!" | {termText b.ending}") bir.functions).flatten.map (fun line =>
      (line.replace "ConcreteSpec.StageInterface." "").replace "ConcreteSpec.Core." "") ++
    bir.sites.toList.map fun e => s!"site {e.kind.name} {e.origin.lexical.line}:{e.origin.lexical.col}"

end BIRText

/-- Check the registered outputs of one source against the expectation, then write the link
inputs exactly as `concrete build` writes them (`Main.lean`): `component.ll` and `launcher.ll`
from the LLVM output, `lcb_body.s` assembled from the LCB output and `lcb_rt.ssa` from its
runtime input. -/
def emitRegistered (path : String) (src : ConcreteSpec.StageInterface.Source) (target : LCB.Target)
    (carriers : LCBCarriers target) (llvm : LLVMOut target) (dir : System.FilePath)
    (expectation : List String) : IO UInt32 := do
  let lcb := carriers.output
  let some expected := parseExpectation expectation | IO.eprintln "invalid source expectation"; return 2
  let lines := lcb.sites.toList.mapM (·.diagnosticLine src.project)
  unless lines.isSome && llvm.sites.toList.mapM (·.diagnosticLine src.project) == lines do
    IO.eprintln s!"{path}: the LLVM and LCB trap tables render different diagnostics"; return 1
  -- LCB's own evaluator on the registered body, decoded through the registered return-word ABI.
  let .returned (.word word) := LeanCompilerBackend.Verified.Source.evaluateFunction lcb.body #[] 100000
    | IO.eprintln s!"{path}: LCB's evaluator does not return a word"; return 1
  -- The BIR oracle on the same run's BIR carrier, before the LCB observation is compared.
  let birStatus ← checkBIR path carriers.bir expected word
  unless birStatus == 0 do return birStatus
  let status ← match expected, LCBWordLemmas.decodeReturnWord word with
    | .exit status stderr, .exit actual =>
      if status != actual.toNat then return 10
      unless stderr.isEmpty do return 16
      pure status
    | .trap kind index stderr, .trap slot =>
      if slot != index then return 11
      let some entry := lcb.sites[slot]? | return 10
      if registeredTrapKind entry.kind != kind then return 12
      unless (entry.diagnosticLine src.project).map String.toUTF8 == some stderr do return 16
      pure 134
    | _, _ => return 10
  -- On every host, LCB's verified first path (the `aarch64-macos` target) must admit the body.
  if let .error msg := EmitLCB.assembleFunction .aarch64Macos lcb.body then
    IO.eprintln s!"{path}: LCB first path: {(LCB.assembleRefusal msg).message}"; return 1
  let assembly ← match EmitLCB.assemble lcb with
    | .ok text => pure text
    | .error e =>
      match LCB.assembleRefusal e with
      | .backendProfile .. => return 17
      | refusal => IO.eprintln s!"{path}: LCB: {refusal.message}"; return 1
  IO.FS.createDirAll dir
  -- The run's own BIR carrier, LCB source function and LCB jobs, for the cross-build
  -- reproducibility comparison (`repro_compare.py`).
  IO.FS.writeFile (dir / "bir.txt") (birText carriers.bir)
  IO.FS.writeFile (dir / "lcb_source.txt") (reprStr lcb.body ++ "\n")
  IO.FS.writeFile (dir / "lcb_job.txt")
    (reprStr (Concrete.Backend.LCBJob.lcbFunctionJob lcb.body) ++ "\n" ++
      String.join (List.map (fun (fn, job) => s!"{reprStr fn} {reprStr job}\n") lcb.additionalJobs))
  IO.FS.writeFile (dir / "lcb_body.ssa") (LCB.render lcb.body)
  IO.FS.writeBinFile (dir / "component.ll") (llvm.bytesAt .component)
  IO.FS.writeBinFile (dir / "launcher.ll") (llvm.bytesAt .launcher)
  IO.FS.writeFile (dir / "lcb_body.s") assembly
  IO.FS.writeBinFile (dir / "lcb_rt.ssa") lcb.runtimeInput
  writeExpectedBytes dir (toString status) expected.stderr
  return 0

/-- The Memory carrier of the registered checked run at `profile`: the front end
`Driver.front`, then `Driver.afterAdmissionCarriers`, whose final output is the run's
(`Driver.run_checked`, `Driver.afterAdmissionCarriers_output`). -/
private def registeredMemory (profile : Concrete.Interfaces.Profile)
    (src : ConcreteSpec.StageInterface.Source) :
    Option (Concrete.Memory.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) := do
  let passes := Concrete.Driver.production profile
  let .ok admitted := Concrete.Driver.front passes src | none
  let .ok carriers := Concrete.Driver.afterAdmissionCarriers passes admitted | none
  return carriers.memory

/-- The step bound of a Memory evaluation; a fixture needs a few steps per binding. -/
private def memoryFuel : Nat := 100000

/-- Evaluate a Memory program with `Memory.Evaluate.evaluate` (a successful evaluation is an
execution of `Interfaces.Memory.Execution` with that observation, `evaluate_sound`) and compare it
with the expected exit status: 0 on a match, 10 on any other observation, 1 on a refusal. -/
def checkMemoryExit {profile : Concrete.Interfaces.Profile} (path : String)
    (memory : Concrete.Memory.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile)
    (expected : Nat) : IO UInt32 := do
  match Concrete.Memory.Evaluate.evaluate memory memoryFuel with
  | .ok (.returned status stderr) =>
    if status.toNat == expected && stderr.isEmpty then return 0
    IO.eprintln s!"{path}: Memory execution returned {status}, expected {expected}"; return 10
  | .ok _ => IO.eprintln s!"{path}: Memory execution did not return {expected}"; return 10
  | .error refusal =>
    IO.eprintln s!"{path}: Memory evaluator refused: {repr refusal}"; return 1

/-- The registered Memory carrier of `src` at `profile`, checked against an expected exit. -/
def checkRegisteredMemory (path : String) (profile : Concrete.Interfaces.Profile)
    (src : ConcreteSpec.StageInterface.Source) (expected : Nat) : IO UInt32 := do
  let some memory := registeredMemory profile src
    | IO.eprintln s!"{path}: the registered run has no Memory carrier"; return 1
  checkMemoryExit path memory expected

/-- Replace every returned operand of a Memory program by the one-byte literal `value`. -/
private def returnLiteral {profile : Concrete.Interfaces.Profile} (value : UInt8)
    (memory : Concrete.Memory.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) :
    Concrete.Memory.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile :=
  { memory with functions := List.map (fun (fn, locals, graph) =>
      (fn, locals, { graph with blocks := graph.blocks.map fun block =>
        match block.ending with
        | .ret (some ⟨ty, _⟩) => { block with ending := .ret (some ⟨ty, .literal ⟨[value]⟩⟩) }
        | _ => block })) memory.functions }

/-- Replace every returned operand of a BIR program by the one-byte literal `value`. -/
private def birReturnLiteral {profile : Concrete.Interfaces.Profile} (value : UInt8)
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) :
    Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile :=
  { bir with functions := List.map (fun (fn, locals, graph) =>
      (fn, locals, { graph with blocks := graph.blocks.map fun block =>
        match block.ending with
        | .ret (some ⟨ty, _⟩) => { block with ending := .ret (some ⟨ty, .literal ⟨[value]⟩⟩) }
        | _ => block })) bir.functions }

/-- The Core program of `input` through the scalar front end, an independent reference for the
expected outcome. -/
private def referenceCore (input : Concrete.Stages.Input) (purpose : ConcreteSpec.StageInterface.SurfacePreparation.Purpose) :
    Option (ConcreteSpec.Surface0.Program × ConcreteSpec.Program) := do
  let .ok ast := Concrete.Parse.parseForDriver input.stageSource | none
  let .ok core := Concrete.Admission.prepareParsed purpose ast | none
  return (ast, Concrete.Core.toCore core.program)

def emitSource (path actual : String) (dir : System.FilePath) (expectation : List String)
    (target : LCB.Target) : IO UInt32 := do
  let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile actual)
    | IO.eprintln s!"invalid project path: {path}"; return 1
  let src := input.stageSource
  match expectation, registeredLCBCarriers .checked target src with
  | ["pending-refusal", status, kind], .error refusal =>
    if toString refusal.exitCode == status && pendingRefusalMatches kind refusal then
      IO.println s!"pending diagnostic fields: {path} ({kind})"
      return 0
    return 13
  | ["refuse", status, kind, rule, primary, related], .error (actual@(.source _)) =>
    unless toString actual.exitCode == status do return 13
    let some expected := parseRefusal input.fileId kind rule primary related | return 2
    checkSourceRefusal input target expected actual
  | "refuse" :: _, _ | "pending-refusal" :: _, _ => return 13
  | ["llvm", "exit", status, "lcb", "resource", resource, bound, measurement], result =>
    let some (_, p) := referenceCore input .admission | IO.eprintln s!"{path}: reference front end refused"; return 1
    unless status.toNat?.any (fun n => Concrete.Core.run p (p.body.length + 1) == .exit n) do
      return 10
    unless (registeredLLVM .checked target src).isOk do
      IO.eprintln s!"{path}: the registered LLVM route refused"; return 1
    let some n := status.toNat? | return 2
    let memoryStatus ← checkRegisteredMemory path (Concrete.Driver.productionProfile .llvm target) src n
    unless memoryStatus == 0 do return memoryStatus
    match result with
    | .error (refusal@(.backendResource "LCB" resourceFound measured limit)) =>
      unless refusal.exitCode == 2 && resource == resourceFound && bound.toNat? == some limit &&
          measurement.toNat? == some measured && measured > limit do return 15
      IO.println s!"ok   {path}: LCB {resourceFound}: {measured} exceeds {limit}"
      return 0
    | .error (.backendProfile ..) => return 17
    | _ => return 15
  | ["trap", kind, _, _], .error (.source (.core ..)) =>
    let some (_, p) := referenceCore input .eligibility | IO.eprintln "elaboration failed"; return 1
    let .trap actualKind := Concrete.Core.run p (p.body.length + 1)
      | IO.eprintln s!"{path}: Core evaluator did not trap"; return 10
    unless fixtureTrapKind actualKind == kind do
      IO.eprintln s!"{path}: Core evaluator trap kind mismatch"; return 12
    match registeredLCBCarriers .unchecked target src, registeredLLVM .unchecked target src with
    | .ok carriers, .ok llvm => emitRegistered path src target carriers llvm dir expectation
    | .error e, _ | _, .error e => IO.eprintln s!"{path}: unchecked route: {e.message}"; return 1
  | "exit" :: _, .ok carriers =>
    let some expected := parseExpectation expectation | IO.eprintln "invalid source expectation"; return 2
    let .exit n stderr := expected | IO.eprintln "expected source exit"; return 2
    unless stderr.isEmpty do return 16
    let some (ast, p) := referenceCore input .admission | IO.eprintln s!"{path}: reference front end refused"; return 1
    unless Concrete.Core.run p (p.body.length + 1) == .exit n do
      IO.eprintln s!"{path}: Core evaluator did not exit with {n}"; return 10
    unless ConcreteSpec.Slice0Source.outcome (ConcreteSpec.Slice0Source.run ast) == .exit n do
      IO.eprintln s!"{path}: AST evaluator did not exit with {n}"; return 10
    let memoryStatus ← checkRegisteredMemory path (Concrete.Driver.productionProfile .lcb target) src n
    unless memoryStatus == 0 do return memoryStatus
    unless carriers.output.sites.isEmpty do
      IO.eprintln s!"{path}: admitted slice-0 additions retained trap sites"; return 1
    match registeredLLVM .checked target src with
    | .ok llvm => emitRegistered path src target carriers llvm dir expectation
    | .error e => IO.eprintln s!"{path}: {e.code}: {e.message}"; return 1
  | _, .error (.backendProfile ..) => return 17
  | _, .error e =>
    IO.eprintln s!"{path}: unexpected refusal {e.code}: {e.message}"; return 1
  | _, .ok _ =>
    IO.eprintln s!"{path}: invalid expectation or trapping source passed admission"; return 1

/-- A body that branches back to itself forever. -/
def loopBody : Program :=
  { blocks := [{ params := [], insts := [], term := .br 1 [] },
               { params := [], insts := [], term := .br 1 [] }], sites := [] }

def emitLoop (dir : System.FilePath) (target : LCB.Target) : IO UInt32 := do
  unless wf loopBody && run loopBody 1000 == .outOfFuel do
    IO.eprintln "loop: not a well-formed diverging body"; return 1
  match LCB.emit loopBody with
  | .error msg => IO.eprintln s!"loop: adapter: {msg.message}"; return 1
  | .ok (f, tbl) =>
    if (LCB.evalBody f 10000).isSome then IO.eprintln "loop: LCB's evaluator returns"; return 1
    unless ← writeBackends dir target loopBody (LLVM.module loopBody) (f, tbl) do
      return lcbProfileStatus (LCB.job f) 1
    writeExpected dir "incomplete" ""
    return 0

/-- One site, and a body returning `256 + 1`: past the table, so the word encodes nothing. -/
def emitInvalid (dir : System.FilePath) (target : LCB.Target) : IO UInt32 := do
  let tbl : SiteTable := [Examples.plusSite]
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "llvm.ll")
    ("define i32 @concrete_body() {\nentry:\n  ret i32 257\n}\n\n" ++ Runtime.llvm tbl)
  let f : LeanCompilerBackend.Verified.Source.Function :=
    { resultWidth := .word, parameters := #[], valueWidths := #[],
      blocks := #[{ phis := #[], instructions := #[], terminator := .ret (.literal (LCB.word 257)) }] }
  unless ← writeLcb dir target (f, tbl) do return lcbProfileStatus (LCB.job f) 1
  writeExpected dir "134" "concrete: runtime: invalid result word\n"
  return 0

def withTarget (name : String) (k : LCB.Target → IO UInt32) : IO UInt32 :=
  match LCB.Target.ofName name with
  | some t => k t
  | none => do IO.eprintln s!"unsupported profile target {name}"; return 17

-- Reorder the two entries and remap operands so the runtime line is unchanged.
private def reorderTrapTable (p : Program) : Program :=
  { p with
    sites := p.sites.reverse
    blocks := p.blocks.map fun block =>
      match block.term with
      | .trap index => { block with term := .trap (1 - index) }
      | _ => block }

def main (args : List String) : IO UInt32 := do
  match args with
  | ["list"] => do
    for (n, _) in Examples.all do IO.println n
    return 0
  | "emit" :: name :: dir :: t :: expectation => withTarget t (emit name dir expectation)
  | "source" :: path :: actual :: dir :: t :: expectation =>
    withTarget t (emitSource path actual dir expectation)
  | ["backend-profile"] => checkBackendProfile
  | ["control-unsupported-lcb-profile"] => do
    let some (_, p) := Examples.all.find? (·.1 == "answer") | return 1
    let .ok (f, _) := LCB.emit p | return 1
    let job := LCB.job f
    if lcbProfileStatus job 15 != 15 then return 1
    else return lcbProfileStatus { job with code := { job.code with version := 0 } } 15
  | "control-reordered-traps" :: name :: dir :: t :: expectation =>
    withTarget t fun target => do
      let some (_, p) := Examples.all.find? (·.1 == name) | return 2
      unless p.sites.length == 2 do return 2
      emitProgram name (reorderTrapTable p) dir expectation target
  | ["control-wrong-compiler-origin", path, actual] => do
    let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile actual)
      | IO.eprintln s!"invalid project path: {path}"; return 1
    let some expected := parseRefusal input.fileId "unreachable_statement" "STMT-14@1" "28:37:1:29" "-"
      | return 2
    checkSourceRefusal input .x86_64Linux expected (.source (.surface (.unreachable ⟨18, 27, 1, 19, ⟨0⟩⟩)))
  | ["control-memory-oracle", path, actual, t, status] =>
    withTarget t fun target => do
      let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile actual)
        | IO.eprintln s!"invalid project path: {path}"; return 1
      let some n := status.toNat? | return 2
      let some memory := registeredMemory (Concrete.Driver.productionProfile .lcb target) input.stageSource
        | IO.eprintln s!"{path}: the registered run has no Memory carrier"; return 1
      let other := (n + 1) % 256
      -- The registered carrier meets its expectation; a different expectation, or the same
      -- carrier returning a different literal, is an observation mismatch (10).
      unless (← checkMemoryExit path memory n) == 0 do return 1
      unless (← checkMemoryExit path memory other) == 10 do return 1
      unless (← checkMemoryExit path (returnLiteral (UInt8.ofNat other) memory) n) == 10 do return 1
      unless (← checkMemoryExit path (returnLiteral (UInt8.ofNat other) memory) other) == 0 do return 1
      return 0
  | "control-bir-oracle" :: path :: actual :: t :: route :: expectation =>
    withTarget t fun target => do
      let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile actual)
        | IO.eprintln s!"invalid project path: {path}"; return 1
      let some expected := parseExpectation expectation | return 2
      let r : Concrete.Interfaces.Route := if route == "checked" then .checked else .unchecked
      let .ok carriers := registeredLCBCarriers r target input.stageSource
        | IO.eprintln s!"{path}: the registered {route} run refused"; return 1
      let .returned (.word word) :=
          LeanCompilerBackend.Verified.Source.evaluateFunction carriers.output.body #[] 100000
        | IO.eprintln s!"{path}: LCB's evaluator does not return a word"; return 1
      -- The registered carrier meets its expectation and LCB's word.
      unless (← checkBIR path carriers.bir expected word) == 0 do return 1
      match expected with
      | .exit status stderr =>
        let other := (status + 1) % 256
        -- A different expectation is an observation mismatch (10).
        unless (← checkBIR path carriers.bir (.exit other stderr) word) == 10 do return 1
        -- A carrier returning a different literal misses the expectation (10), and when the
        -- expectation follows it, only its result word differs from LCB's (1).
        let changed := birReturnLiteral (UInt8.ofNat other) carriers.bir
        unless (← checkBIR path changed expected word) == 10 do return 1
        unless (← checkBIR path changed (.exit other stderr) word) == 1 do return 1
      | .trap kind index stderr =>
        -- Another slot (11), another kind (12) or other stderr bytes (16) is refused.
        unless (← checkBIR path carriers.bir (.trap kind (index + 1) stderr) word) == 11 do return 1
        unless (← checkBIR path carriers.bir (.trap "division_by_zero" index stderr) word) == 12 do return 1
        unless (← checkBIR path carriers.bir (.trap kind index (stderr.push 10)) word) == 16 do return 1
        -- With LCB's word for another slot, only the result-word comparison fails (1).
        unless (← checkBIR path carriers.bir expected
            (LCBWordLemmas.trapWordBits (index + 1))) == 1 do return 1
      return 0
  | ["control-comment-offsets", t] =>
    withTarget t fun target => do
      -- Changing a comment moves the trap origin's byte offsets; the link inputs stay the same,
      -- and each registered unchecked run's BIR carrier gives exactly the specified overflow
      -- observation (slot 0, overflow, the exact stderr line, which names the operator's line
      -- and column, not its byte offsets) with the concrete encoded trap word of slot 0, which
      -- is also LCB's evaluator's word on that run's body.
      let expected : Expectation := .trap "arithmeticOverflow" 0
        "concrete: trap: overflow at src/a.con:3:14 (site 0)\n".toUTF8
      let trapWord := LCBWordLemmas.trapWordBits 0
      let runs ← ["// x", "// longer"].mapM fun comment => do
        let .ok input := Concrete.Stages.Input.load "src/a.con"
            (comment ++ "\nfn main() -> u8 {\n  return 200 + 56;\n}\n").toUTF8
          | throw (IO.userError "control source did not load")
        let .ok carriers := registeredLCBCarriers .unchecked target input.stageSource
          | throw (IO.userError "registered unchecked LCB run refused")
        let .ok llvm := registeredLLVM .unchecked target input.stageSource
          | throw (IO.userError "registered unchecked LLVM run refused")
        pure (carriers, llvm)
      let [(a, llvmA), (b, llvmB)] := runs | return 1
      unless a.bir.sites.toList.map (·.origin) != b.bir.sites.toList.map (·.origin) do
        IO.eprintln "the comment did not move the trap origin"; return 1
      unless llvmA.bytesAt .component == llvmB.bytesAt .component &&
          llvmA.bytesAt .launcher == llvmB.bytesAt .launcher do
        IO.eprintln "the LLVM link inputs differ"; return 1
      unless a.output.runtimeInput == b.output.runtimeInput do
        IO.eprintln "the LCB runtime inputs differ"; return 1
      for (name, carriers) in [("// x", a), ("// longer", b)] do
        let .returned (.word word) :=
            LeanCompilerBackend.Verified.Source.evaluateFunction carriers.output.body #[] 100000
          | IO.eprintln s!"{name}: LCB's evaluator does not return a word"; return 1
        unless word == trapWord do
          IO.eprintln s!"{name}: LCB's evaluator returns {word}, not the slot-0 trap word {trapWord}"; return 1
        let status ← checkBIR s!"control-comment-offsets ({name})" carriers.bir expected word
        unless status == 0 do
          IO.eprintln s!"{name}: the BIR observation is not the specified overflow observation ({status})"; return 1
      return 0
  | ["control-pinned-bir", t] =>
    withTarget t fun target => do
      -- The exact BIR of two registered runs, pinned as the scalar pipeline's BIR was: the
      -- checked answer is one discharged addition of two literals returned directly, and the
      -- unchecked overflow is one residual addWithOverflow branching to its trap at the
      -- operator's line and column.
      let u8 := "EarlyTy.scalar (CTy.int (IntTy.u8))"
      let cases := [
        ("checked answer", Concrete.Interfaces.Route.checked, "fn main() -> u8 { return 20 + 22; }",
          ["b1[]:  | jump b0[]",
           s!"b0[]: op Operator.arithmetic (MachineOp.plain (ArithOp.add)) [{u8}, {u8}] -> {u8} v0 " ++
             s!"[lit[20], lit[22]] [check 0 TrapKind.overflow discharged] [] | ret (some ({u8}:v0))"]),
        ("unchecked overflow", .unchecked, "// x\nfn main() -> u8 {\n  return 200 + 56;\n}\n",
          ["b3[]:  | jump b0[]",
           s!"b0[]: addWithOverflow IntTy.u8 v0 v1 lit[200] lit[56] | branch v1 b1[] b2[{u8}:v0]",
           "b1[]:  | trap 0",
           s!"b2[v2]:  | ret (some ({u8}:v2))",
           "site overflow 3:14"])]
      for (name, route, text, expected) in cases do
        let .ok input := Concrete.Stages.Input.load "src/a.con" text.toUTF8
          | IO.eprintln s!"{name}: control source did not load"; return 1
        let .ok carriers := registeredLCBCarriers route target input.stageSource
          | IO.eprintln s!"{name}: the registered run refused"; return 1
        let actual := birShape carriers.bir
        unless actual == expected do
          IO.eprintln s!"{name}: the registered BIR differs from the pinned BIR:"
          for line in actual do IO.eprintln s!"  {line}"
          return 1
      return 0
  | ["control-mixed-residual", t] =>
    withTarget t fun target => do
      -- Mixed discharged/residual sites at the registered boundary that accepts them, the
      -- after-admission chain (`Driver.afterAdmissionCarriers`: `lowerCore` through `emit`) on
      -- an `Admitted` whose evidence discharges the first addition only. That evidence is the
      -- registered admission's own first discharge group: admission discharges every addition
      -- of a program it accepts, so the mixed input keeps a subset of it. The residual second
      -- addition keeps its source location (line 3, column 12, its own operation and evidence
      -- key) and moves from unchecked slot 1 to residual slot 0 in the BIR carrier and in both
      -- backends' trap tables; dropping the other group leaves the first addition at slot 0.
      let load (text : String) : IO ConcreteSpec.StageInterface.Source := do
        let .ok input := Concrete.Stages.Input.load "src/mix.con"
            ("fn main() -> u8 {\n  let a: u8 = 1 + 2;\n  return " ++ text ++ ";\n}\n").toUTF8
          | throw (IO.userError "control source did not load")
        pure input.stageSource
      let lcbPasses := Concrete.Driver.production (Concrete.Driver.productionProfile .lcb target)
      let llvmPasses := Concrete.Driver.production (Concrete.Driver.productionProfile .llvm target)
      -- `fits` is admitted with both additions discharged; `overflows` differs only in the last
      -- digit of the second addition, which overflows, so admission refuses it.
      let fits ← load "a + 252"
      let overflows ← load "a + 253"
      let .ok admitted := Concrete.Driver.front lcbPasses fits
        | IO.eprintln "the registered front end refused the fitting source"; return 1
      let [(first, firstGroup), (second, secondGroup)] := admitted.discharges
        | IO.eprintln "admission did not discharge exactly the two additions"; return 1
      unless (Concrete.Driver.front lcbPasses overflows).toOption.isNone do
        IO.eprintln "admission accepted the overflowing source"; return 1
      let .ok unchecked := registeredLCB .unchecked target fits
        | IO.eprintln "the registered unchecked run refused the source"; return 1
      let #[uFirst, uSecond] := unchecked.sites
        | IO.eprintln "the unchecked trap table does not keep both additions"; return 1
      unless uFirst.origin.operation == first && uSecond.origin.operation == second do
        IO.eprintln "the unchecked slots are not the two additions in source order"; return 1
      -- The two identities, from the source alone: the reference elaboration's statement
      -- positions and the identity scheme's key of each statement's binding construct.
      let .ok ast := Concrete.Parse.parseForDriver fits
        | IO.eprintln "the reference parser refused the fitting source"; return 1
      let .ok reference := Concrete.Admission.prepareParsed .admission ast
        | IO.eprintln "the reference elaboration refused the fitting source"; return 1
      let roots := reference.located.bindings.map fun b =>
        (⟨.binding, b.name, []⟩ : ConcreteSpec.Core.KeyConstruct)
      let identity (position : Nat) : Option (ConcreteSpec.Core.SiteId × ConcreteSpec.Core.StableKey) :=
        roots[position]?.map fun root =>
          (⟨position⟩, ⟨.function ConcreteSpec.StageInterface.earlyEntry, root.key (roots.take position)⟩)
      unless roots.length == 2 &&
          identity 0 == some (uFirst.origin.operation, uFirst.origin.evidenceKey) &&
          identity 1 == some (uSecond.origin.operation, uSecond.origin.evidenceKey) do
        IO.eprintln "the additions' operations or evidence keys are not their source identities"; return 1
      unless uSecond.origin.lexical.line == 3 && uSecond.origin.lexical.col == 12 do
        IO.eprintln "the second addition's origin is not its operator at 3:12"; return 1
      -- Each mixed input keeps one discharge group; the other addition is the single residual.
      for (kept, residual, label) in [((first, firstGroup), uSecond, "first discharged"),
          ((second, secondGroup), uFirst, "second discharged")] do
        let mixed := { admitted with discharges := [kept] }
        let .ok lcb := Concrete.Driver.afterAdmissionCarriers lcbPasses mixed
          | IO.eprintln s!"{label}: the after-admission chain refused the mixed evidence"; return 1
        let .ok llvm := Concrete.Driver.afterAdmissionCarriers llvmPasses mixed
          | IO.eprintln s!"{label}: the LLVM after-admission chain refused the mixed evidence"; return 1
        let tables := [("BIR", lcb.bir.sites), ("LCB", lcb.output.sites), ("LLVM", llvm.output.sites)]
        for (name, table) in tables do
          let #[entry] := table
            | IO.eprintln s!"{label}: the {name} trap table keeps {table.size} site(s), expected 1"; return 1
          unless entry.origin == residual.origin do
            IO.eprintln s!"{label}: {name} residual slot 0 is not the undischarged addition's origin"; return 1
        -- The residual check passes on the fitting source: BIR and LCB both return 255.
        let .ok (.returned value _) := Concrete.BIR.Evaluate.evaluate lcb.bir birFuel
          | IO.eprintln s!"{label}: the BIR carrier does not return"; return 1
        unless value.toNat == 255 do
          IO.eprintln s!"{label}: the BIR carrier returns {value}, expected 255"; return 1
        let .returned (.word word) :=
            LeanCompilerBackend.Verified.Source.evaluateFunction lcb.output.body #[] 100000
          | IO.eprintln s!"{label}: LCB's evaluator does not return a word"; return 1
        unless Concrete.BIR.Evaluate.resultWord lcb.bir (.returned value ByteArray.empty) == some word do
          IO.eprintln s!"{label}: LCB's word {word} is not the BIR result word"; return 1
      -- The trapping residual: the overflowing source's own elaborated Core (the registered
      -- elaborator's output, prepared as admission prepares it) with the fitting source's first
      -- discharge group, which names the same operation, evidence key and operands: the first
      -- statement is byte-identical. Its residual second addition traps at slot 0 with its own
      -- location in the diagnostic, and LCB's word is the slot-0 trap word.
      let r := Concrete.Interfaces.registry lcbPasses
      let .ok stream := r.lexer.run overflows | IO.eprintln "lexer refused the overflowing source"; return 1
      let .ok parsed := r.parser.run stream | IO.eprintln "parser refused the overflowing source"; return 1
      let .ok pending := r.elaborator.run parsed
        | IO.eprintln "elaborator refused the overflowing source"; return 1
      let .ok core := pending.prepare | IO.eprintln "the overflowing source did not prepare"; return 1
      unless core.machineProgram.origins.find? (·.1 == first) ==
          admitted.core.machineProgram.origins.find? (·.1 == first) do
        IO.eprintln "the first addition's origin differs between the two sources"; return 1
      let trapping : ConcreteSpec.StageInterface.Admitted _ := ⟨core, [(first, firstGroup)]⟩
      let .ok lcb := Concrete.Driver.afterAdmissionCarriers lcbPasses trapping
        | IO.eprintln "the after-admission chain refused the trapping mixed evidence"; return 1
      let #[entry] := lcb.output.sites
        | IO.eprintln "the trapping mixed run does not keep exactly one site"; return 1
      unless entry.origin.lexical == uSecond.origin.lexical && entry.origin.operation == second do
        IO.eprintln "the trapping residual is not the second addition at its own location"; return 1
      let .returned (.word word) :=
          LeanCompilerBackend.Verified.Source.evaluateFunction lcb.output.body #[] 100000
        | IO.eprintln "LCB's evaluator does not return a word on the trapping mixed run"; return 1
      unless word == LCBWordLemmas.trapWordBits 0 do
        IO.eprintln s!"LCB's evaluator returns {word}, not the slot-0 trap word"; return 1
      let some line := entry.diagnosticLine overflows.project
        | IO.eprintln "the residual site has no diagnostic line"; return 1
      unless line.startsWith "concrete: trap: overflow at src/mix.con:3:12 " do
        IO.eprintln s!"the residual diagnostic is {line.quote}"; return 1
      -- The reference observation: the registered unchecked run of the overflowing source traps
      -- at its second site (slot 1) with the same diagnostic line.
      let .ok uncheckedTrap := registeredLCB .unchecked target overflows
        | IO.eprintln "the registered unchecked run refused the overflowing source"; return 1
      let .returned (.word uWord) :=
          LeanCompilerBackend.Verified.Source.evaluateFunction uncheckedTrap.body #[] 100000
        | IO.eprintln "LCB's evaluator does not return a word on the unchecked run"; return 1
      unless uWord == LCBWordLemmas.trapWordBits 1 &&
          (uncheckedTrap.sites[1]?.bind (·.diagnosticLine overflows.project)) == some line do
        IO.eprintln "the mixed run's trap is not the unchecked run's second-site observation"; return 1
      checkBIR "control-mixed-residual (trapping)" lcb.bir
        (.trap "arithmeticOverflow" 0 line.toUTF8) word
  | ["loop", dir, t] => withTarget t (emitLoop dir)
  | ["invalid", dir, t] => withTarget t (emitInvalid dir)
  | _ => IO.eprintln "usage: slice0_bir.lean list | backend-profile | emit NAME DIR TARGET EXPECT... | source PATH FILE DIR TARGET EXPECT... | control-memory-oracle PATH FILE TARGET STATUS | control-bir-oracle PATH FILE TARGET ROUTE EXPECT... | control-comment-offsets TARGET | control-mixed-residual TARGET | control-pinned-bir TARGET | (loop | invalid) DIR TARGET"; return 2

-- A checked-add continuation must carry the newest write to a reused slot.
private def overwrittenSlot : Concrete.Memory.Program :=
  ⟨[⟨⟨⟨0⟩, Concrete.Memory.u8Layout⟩, .copy (.lit 1)⟩,
    ⟨⟨⟨0⟩, Concrete.Memory.u8Layout⟩, .copy (.lit 2)⟩,
    ⟨⟨⟨1⟩, Concrete.Memory.u8Layout⟩, .add (.lit 1) (.lit 1) ⟨⟨1⟩, ⟨0, 1, 1, 1, ⟨0⟩⟩⟩ none⟩],
    .var ⟨0⟩⟩

example : Concrete.Memory.run overwrittenSlot = .exit 2 := by rfl

example :
    (match Concrete.SSA.lower "a.con" overwrittenSlot with
     | .ok p => Concrete.BIR.run p (p.blocks.length + 1)
     | .error _ => .stuck) = .exited 2 := by cbv
