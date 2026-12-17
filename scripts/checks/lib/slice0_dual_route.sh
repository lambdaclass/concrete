# shellcheck shell=bash
# bounded_tool -l LOG reads LOG only after CMD, which writes it, has finished.
# shellcheck disable=SC2094
# Reusable dual-route native build, pinned replay, process observation,
# checked-publication verification, and fault-injection helpers extending
# scripts/checks/lib/slice0_native.sh.
#
# Callers source gate_env.sh and bounded.sh first, then source this file and
# call `dual_route_init ROOT_DIR WORK_DIR`.
#
# The embedded Lean emitter/verifier takes every route artifact from the
# registered pipeline (Concrete/Driver/Registry.lean): the checked route is
# `Driver.build`, exactly what `concrete build` runs, and the unchecked route is
# `Driver.run (production _) .unchecked`. The legacy front end and Core
# evaluator serve only as independent references for expected sites/outcomes.
#
# Every tool runs under bounded_run and limited_exec.sh; executables under test, under the
# observer, which applies their limits itself (dual_route_observe). No multi-name
# declaration uses an expansion initializer (scripts/checks/shell_assignments.sh).

dual_route_init() {
  local root_arg=$1
  local work_arg=$2
  DUAL_ROUTE_ROOT=$(cd -- "$root_arg" && pwd -P)
  DUAL_ROUTE_WORK=$(cd -- "$work_arg" && pwd -P)
  DUAL_ROUTE_NATIVE="$DUAL_ROUTE_ROOT/scripts/checks/lib/slice0_native.sh"
  DUAL_ROUTE_MANIFEST_PY="$DUAL_ROUTE_ROOT/scripts/checks/lib/test_manifest.py"
  DUAL_ROUTE_LIMITED_EXEC="$DUAL_ROUTE_ROOT/scripts/checks/lib/limited_exec.sh"
  DUAL_ROUTE_CLI=${CONCRETE_DUAL_ROUTE_CLI:-"$DUAL_ROUTE_ROOT/.lake/build/bin/concrete"}
  DUAL_ROUTE_LCB="$DUAL_ROUTE_ROOT/.lake/packages/lean-compiler-backend/.lake/build/bin/lcb"
  DUAL_ROUTE_EMIT_SECS=${DUAL_ROUTE_EMIT_SECS:-120}
  DUAL_ROUTE_NATIVE_SECS=${DUAL_ROUTE_NATIVE_SECS:-300}
  DUAL_ROUTE_RUN_SECS=${DUAL_ROUTE_RUN_SECS:-10}
  DUAL_ROUTE_RUN_RETRY=${DUAL_ROUTE_RUN_RETRY:-20}
  DUAL_ROUTE_CAPPED=(bash "$DUAL_ROUTE_LIMITED_EXEC" 65536)

  : "${CONCRETE_SLICE0_CLANG:?run inside nix develop}"
  : "${CONCRETE_SLICE0_REFERENCE_CLANG:?run inside nix develop}"
  [[ "$CONCRETE_SLICE0_CLANG" = /* ]] || {
    echo "slice0_dual_route: CONCRETE_SLICE0_CLANG must be an absolute path" >&2
    return 2
  }
  [[ "$CONCRETE_SLICE0_REFERENCE_CLANG" = /* ]] || {
    echo "slice0_dual_route: CONCRETE_SLICE0_REFERENCE_CLANG must be an absolute path" >&2
    return 2
  }
  DUAL_ROUTE_TARGET=$(bash "$DUAL_ROUTE_NATIVE" target)
  DUAL_ROUTE_RUNTIME_PREMISES="$DUAL_ROUTE_WORK/runtime-premises.expected"

  # Small POSIX waitpid observer: runs one target executable with RLIMIT_CORE=0
  # and optional RLIMIT_AS, waits on the child directly, and records normal exit
  # status and terminating signal separately without collapsing signals into 128+S.
  # It classes the raw wait status by bounded_exec.py's rule (`termination`, imported from
  # lib/): a signal the program does not raise itself, or exit 126 or 127 of an executable
  # started through a loader or an interpreter, is not the program's own end, so the observer
  # writes no record and exits 3 (a tool failure: the harness is INCOMPLETE).
  DUAL_ROUTE_OBSERVER_PY="$DUAL_ROUTE_WORK/dual_route_observe.py"
  {
    printf 'BOUNDED_EXEC_DIR = %s\n' "$(python3 -I -c 'import sys; print(repr(sys.argv[1]))' "$DUAL_ROUTE_ROOT/scripts/checks/lib")"
    cat <<'PYTHON'
import os
import platform
import resource
import sys

sys.path.insert(0, BOUNDED_EXEC_DIR)
from bounded_exec import termination  # noqa: E402


def main(argv):
    try:
        sep = argv.index("--")
    except ValueError:
        print("dual_route_observe: missing --", file=sys.stderr)
        return 2
    opts = argv[:sep]
    cmd = argv[sep + 1:]
    if len(opts) != 4 or opts[0] != "--meta" or opts[2] != "--mem-mb" or not cmd:
        print("dual_route_observe: usage: --meta FILE --mem-mb INT -- EXE [ARGS...]", file=sys.stderr)
        return 2
    meta = opts[1]
    try:
        mem_mb = int(opts[3])
    except ValueError:
        print(f"dual_route_observe: invalid mem-mb {opts[3]!r}", file=sys.stderr)
        return 2
    if mem_mb < 0:
        print(f"dual_route_observe: negative mem-mb {mem_mb}", file=sys.stderr)
        return 2

    try:
        os.unlink(meta)
    except FileNotFoundError:
        pass

    sys.stdout.flush()
    sys.stderr.flush()

    r_fd, w_fd = os.pipe()
    os.set_inheritable(r_fd, False)
    os.set_inheritable(w_fd, False)
    pid = os.fork()
    if pid == 0:
        os.close(r_fd)
        try:
            resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
            if platform.system() == "Linux" and mem_mb > 0:
                limit = mem_mb * 1024 * 1024
                _, hard = resource.getrlimit(resource.RLIMIT_AS)
                if hard != resource.RLIM_INFINITY and hard < limit:
                    raise OSError(f"the hard address-space limit {hard} is below the cap {limit}")
                resource.setrlimit(resource.RLIMIT_AS, (limit, limit))
            os.execv(cmd[0], cmd)
        except BaseException as exc:
            msg = f"{type(exc).__name__}: {exc}".encode("utf-8", "replace")
            try:
                os.write(w_fd, msg)
            except OSError:
                pass
            os.close(w_fd)
            os._exit(127)

    os.close(w_fd)
    err_chunks = []
    while True:
        try:
            chunk = os.read(r_fd, 4096)
        except InterruptedError:
            continue
        if not chunk:
            break
        err_chunks.append(chunk)
    os.close(r_fd)

    while True:
        try:
            _, wstatus = os.waitpid(pid, 0)
            break
        except InterruptedError:
            continue

    err_bytes = b"".join(err_chunks)
    if err_bytes:
        # Not 126: the watchdog reads 126 and 127 of a command started through an interpreter as
        # its loader's (bounded_exec.py, `loader`), and this is the observer's own answer.
        print(f"dual_route_observe: exec failed: {err_bytes.decode('utf-8', 'replace')}", file=sys.stderr)
        return 4

    if os.WIFEXITED(wstatus):
        code = os.WEXITSTATUS(wstatus)
    elif os.WIFSIGNALED(wstatus):
        code = -os.WTERMSIG(wstatus)
    else:
        print(f"dual_route_observe: unexpected wait status {wstatus}", file=sys.stderr)
        return 125
    kind, value = termination(code, cmd[0]).split(" ")
    if kind == "exit":
        record = f"exit\t{value}\tnone\n"
    elif kind == "signal":
        record = f"signal\tnone\t{value}\n"
    else:
        print(f"dual_route_observe: {kind} {value}: not the program's own end", file=sys.stderr)
        return 3

    tmp_meta = f"{meta}.{os.getpid()}.tmp"
    with open(tmp_meta, "w", encoding="utf-8") as fh:
        fh.write(record)
    os.replace(tmp_meta, meta)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
PYTHON
  } >"$DUAL_ROUTE_OBSERVER_PY"

  DUAL_ROUTE_EMITTER_LEAN="$DUAL_ROUTE_WORK/dual_route_emit.lean"
  cat >"$DUAL_ROUTE_EMITTER_LEAN" <<'LEAN'
import Concrete.Stages
import Concrete.Driver.Registry
import Concrete.Admission
import Concrete.Core
import Concrete.Parse
import Concrete.Backend.EmitLCB
import Concrete.Backend.LCBRefusal
import Concrete.Backend.LCBWordLemmas
import Concrete.Backend.LLVMIR
import Concrete.Backend.Runtime
import Concrete.BIR.Evaluate
import Concrete.CheckAnswer

/-!
Every route emission below comes from the registered pipeline: the checked route is
`Concrete.Driver.build` (exactly what `concrete build` runs) and the unchecked route is
`Concrete.Driver.run (production _) .unchecked`. The legacy front end (`Parse.parseForDriver`,
`Admission.prepareParsed`, `Admission.check`) and the Core evaluator (`Core.run`) are used
only as independent references for expected site sets and outcomes.

`verify-checked` also compares the registered admission evidence (`Admitted.discharges` of
`Driver.sourcePhase`), in full and in order, with the evidence the independently computed
`Admission.check` tokens imply for the admitted Core (`expectedDischarges`), whose operation IDs
and evidence keys come from the source alone (`expectedIdentity`), and separately checks the
registered unchecked trap table against the same identities (`uncheckedIdentityMismatch`).
`verify-observation` also runs the BIR oracle on the BIR carrier of the same
registered run (`Driver.carriers`): well formed by `Driver.carriers_bir_wf`, evaluated by
`BIR.Evaluate.evaluate` (sound for `Interfaces.BIR.Execution`) against the expectation, with its
result word equal to the LCB evaluator's word. `control-bir-oracle` and
`control-admission-evidence` are their negative controls.
-/

open Concrete Concrete.Backend

/-- The production profile at the default budgets, those of a project without a manifest. -/
private abbrev profileOf (backend : Interfaces.BackendKind) (target : LCB.Target) : Interfaces.Profile :=
  Driver.productionProfile backend target Driver.productionSSAWork Driver.productionImageStackBytes

private abbrev LCBOut (target : LCB.Target) :=
  Interfaces.LCBInput (profileOf .lcb target)

private abbrev LLVMOut (target : LCB.Target) :=
  Interfaces.LLVMInput (profileOf .llvm target)

private def parseRoute : String → Option Interfaces.Route
  | "checked" => some .checked
  | "unchecked" => some .unchecked
  | _ => none

/-- The registered LCB output of `route`; the checked route is the CLI's `Driver.build`. -/
private def registeredLCB (route : Interfaces.Route) (target : LCB.Target)
    (src : ConcreteSpec.StageInterface.Source) : Except Refusal (LCBOut target) :=
  match route with
  | .checked => Driver.build .lcb target Driver.productionSSAWork Driver.productionImageStackBytes src
  | .unchecked =>
    (Driver.run (Driver.production (profileOf .lcb target)) .unchecked src).mapError
      (Driver.Failure.toRefusal .lcb)

/-- The registered LLVM output of `route`; the checked route is the CLI's `Driver.build`. -/
private def registeredLLVM (route : Interfaces.Route) (target : LCB.Target)
    (src : ConcreteSpec.StageInterface.Source) : Except Refusal (LLVMOut target) :=
  match route with
  | .checked => Driver.build .llvm target Driver.productionSSAWork Driver.productionImageStackBytes src
  | .unchecked =>
    (Driver.run (Driver.production (profileOf .llvm target)) .unchecked src).mapError
      (Driver.Failure.toRefusal .llvm)

private abbrev LCBCarriers (target : LCB.Target) :=
  Driver.Carriers ConcreteSpec.StageInterface.slice0 (profileOf .lcb target)

/-- Every carrier of one registered LCB run of `route` (`Driver.carriers`). Its final output is
the run's (`Driver.carriers_output`); on the checked route that run is `Driver.build`'s. -/
private def registeredLCBCarriers (route : Interfaces.Route) (target : LCB.Target)
    (src : ConcreteSpec.StageInterface.Source) : Except Refusal (LCBCarriers target) :=
  (Driver.carriers (Driver.production (profileOf .lcb target)) route src).mapError
    (Driver.Failure.toRefusal .lcb)

private def hasSubstr (haystack needle : String) : Bool :=
  !needle.isEmpty && (haystack.splitOn needle).length > 1

private def allCoreIntTys : List ConcreteSpec.Core.IntTy :=
  [.i8, .i16, .i32, .i64, .u8, .u16, .u32, .u64]

private def allLLVMArith : List LLVM.Arithmetic := [.add, .sub, .mul]

/-- Derive each LLVM overflow intrinsic symbol from LLVMIR's own renderer. -/
private def overflowIntrinsicSymbol (op : LLVM.Arithmetic) (ty : ConcreteSpec.Core.IntTy) : String :=
  let w := LLVM.Width.ofCore ty
  let decl := LLVM.render [.declare (.overflowPair w) (.overflow op ty) [.integer w, .integer w]]
  match decl.splitOn "@" with
  | [_, rest] =>
    match rest.splitOn "(" with
    | sym :: _ => "@" ++ sym
    | _ => ""
  | _ => ""

private def allOverflowIntrinsicSymbols : List String :=
  allLLVMArith.flatMap fun op => allCoreIntTys.map fun ty => overflowIntrinsicSymbol op ty

private def llvmSitePrefix : String :=
  let line := LLVM.render [.constant (.site 0) ByteArray.empty]
  match line.splitOn "0 =" with
  | pfx :: _ => pfx
  | _ => ""

private def llvmConstantBytesToken (bytes : ByteArray) : String :=
  let line := LLVM.render [.constant .bad bytes]
  match line.splitOn "] " with
  | [_, rest] =>
    match rest.splitOn "\n" with
    | tok :: _ => tok
    | _ => ""
  | _ => ""

private def qbeSitePrefix : String :=
  let rendered := Runtime.qbeDiagnostics ["x\n"]
  match rendered.splitOn "0 =" with
  | pfx :: _ => pfx
  | _ => ""

private def countLLVMOverflowDecls (text : String) : Nat :=
  (text.splitOn "\n").foldl (fun acc line =>
    if line.startsWith "declare " &&
        allOverflowIntrinsicSymbols.any (fun sym => hasSubstr line (sym ++ "(")) then
      acc + 1
    else acc) 0

private def countLLVMOverflowCalls (text : String) : Nat :=
  (text.splitOn "\n").foldl (fun acc line =>
    if hasSubstr line "call " &&
        allOverflowIntrinsicSymbols.any (fun sym => hasSubstr line (sym ++ "(")) then
      acc + 1
    else acc) 0

private def countLLVMSiteGlobals (text : String) : Nat :=
  (text.splitOn "\n").foldl (fun acc line =>
    if !llvmSitePrefix.isEmpty && line.startsWith llvmSitePrefix then acc + 1 else acc) 0

private def countQBESiteGlobals (text : String) : Nat :=
  (text.splitOn "\n").foldl (fun acc line =>
    if !qbeSitePrefix.isEmpty && line.startsWith qbeSitePrefix then acc + 1 else acc) 0

private def checkDerivedMarkers : IO Bool := do
  if llvmSitePrefix.isEmpty || qbeSitePrefix.isEmpty ||
      allOverflowIntrinsicSymbols.any (fun s => s.isEmpty) then
    IO.eprintln "INTERNAL: failed to derive LLVM/LCB backend markers from renderers"
    return false
  return true

/-- A registered trap-table entry is the entry of an elaborated addition site when its
lexical origin has the operator's exact span and position. -/
private def siteMatchesEntry (s : Elab.SourceSite) (e : Interfaces.TrapEntry) : Bool :=
  e.origin.lexical.startOffset == s.operator.start && e.origin.lexical.endOffset == s.operator.stop &&
    e.origin.lexical.line == s.operator.line && e.origin.lexical.col == s.operator.column

/-- The newline-terminated runtime diagnostic lines of a registered trap table. -/
private def diagnosticLines (src : ConcreteSpec.StageInterface.Source)
    (sites : Interfaces.TrapTable) : Option (List String) :=
  sites.toList.mapM (·.diagnosticLine src.project)

/-- The trap-table slots that the registered LCB body returns through `trapWord`, decoded
with the registered return-word ABI (`LCBWordLemmas.decodeReturnWord`). -/
private def lcbTrapReturnSlots (f : LeanCompilerBackend.Verified.Source.Function) : List Nat :=
  f.blocks.toList.filterMap fun b =>
    match b.terminator with
    | .ret (.literal (.word w)) =>
      match LCBWordLemmas.decodeReturnWord w with
      | .trap slot => some slot
      | .exit _ => none
    | _ => none

/-- The trap slots returned by the LCB body are exactly `0 .. n-1`, each once. -/
private def lcbTrapSlotsExact (f : LeanCompilerBackend.Verified.Source.Function) (n : Nat) : Bool :=
  let slots := lcbTrapReturnSlots f
  slots.length == n && (List.range n).all slots.contains

/-- Run the registered LCB body with LCB's own source semantics. -/
private def evalLCBWord (f : LeanCompilerBackend.Verified.Source.Function) (fuel : Nat) :
    Option (BitVec 32) :=
  match LeanCompilerBackend.Verified.Source.evaluateFunction f #[] fuel with
  | .returned (.word w) => some w
  | _ => none

private def loadSource (context relPath srcPath : String) :
    IO (Option ConcreteSpec.StageInterface.Source) := do
  let bytes ← IO.FS.readBinFile srcPath
  match Stages.Input.load relPath bytes with
  | .ok input => return some input.stageSource
  | .error _ =>
    IO.eprintln s!"{context}: invalid project path: {relPath}"
    return none

/-- Assemble a registered LCB output for its profile target, after first running LCB's
verified first path (`aarch64Macos`) on the same body. -/
private def assembleLCB {target : LCB.Target} (out : LCBOut target) : Except Refusal String := do
  let _ ← (EmitLCB.assembleFunction .aarch64Macos out.body).mapError fun e =>
    .internal s!"LCB first path: {(LCB.assembleRefusal e).render}"
  (EmitLCB.assemble out).mapError LCB.assembleRefusal

/-- The registered launcher is the contract's launcher for its own trap table. -/
private def launcherSelfMatch {target : LCB.Target} (src : ConcreteSpec.StageInterface.Source)
    (out : LLVMOut target) : Bool :=
  match diagnosticLines src out.sites with
  | some lines => out.launcher.items == Interfaces.launcherItems lines
  | none => false

private def writeBackendInputs (src : ConcreteSpec.StageInterface.Source) {target : LCB.Target}
    (llvm : Option (LLVMOut target)) (lcb : Option (LCBOut target)) (outDir : String) : IO UInt32 := do
  let mut files : Array (String × ByteArray) := #[]
  if let some out := llvm then
    unless launcherSelfMatch src out do
      IO.eprintln "INTERNAL: registered LLVM launcher is not the contract launcher of its trap table"
      return 4
    files := files.push ("component.ll", out.bytesAt .component)
    files := files.push ("launcher.ll", out.bytesAt .launcher)
  if let some out := lcb then
    let asm ← match assembleLCB out with
      | .ok asm => pure asm
      | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
    files := files.push ("lcb_body.s", asm.toUTF8)
    files := files.push ("lcb_rt.ssa", out.runtimeInput)
  let dir := System.FilePath.mk outDir
  IO.FS.createDirAll dir
  for (name, bytes) in files do
    IO.FS.writeBinFile (dir / name) bytes
  return 0

private def emitOne (route relPath srcPath outDir targetName backend : String) : IO UInt32 := do
  let some src ← loadSource "emit" relPath srcPath | return 4
  let some r := parseRoute route
    | IO.eprintln (Refusal.usageError s!"unknown route {route}").render; return 2
  let some target := LCB.Target.ofName targetName
    | IO.eprintln s!"INTERNAL: unknown LCB target {targetName}"; return 4
  -- Same backend order as `concrete build`: LCB first, then LLVM.
  let lcb ← if backend == "llvm" then pure none else
    match registeredLCB r target src with
    | .ok out => pure (some out)
    | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
  let llvm ← if backend == "lcb" then pure none else
    match registeredLLVM r target src with
    | .ok out => pure (some out)
    | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
  writeBackendInputs src llvm lcb outDir

/-- Negative-control emitter reproducing the reviewer's mutation: keep the registered checked
route (`Driver.build`, which runs admission) and, after it succeeds on both backends, emit the
registered unchecked route for the selected backend(s). -/
private def emitUncheckedAfterAdmission (mode relPath srcPath outDir targetName : String) : IO UInt32 := do
  let some src ← loadSource "emit-unchecked-after-admission" relPath srcPath | return 4
  let some target := LCB.Target.ofName targetName
    | IO.eprintln s!"INTERNAL: unknown LCB target {targetName}"; return 4
  let checkedLCB ← match registeredLCB .checked target src with
    | .ok out => pure out
    | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
  let checkedLLVM ← match registeredLLVM .checked target src with
    | .ok out => pure out
    | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
  let uncheckedLLVM ← match registeredLLVM .unchecked target src with
    | .ok out => pure out
    | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
  let uncheckedLCB ← match registeredLCB .unchecked target src with
    | .ok out => pure out
    | .error refusal => IO.eprintln refusal.render; return refusal.exitCode
  match mode with
  | "both" => writeBackendInputs src (some uncheckedLLVM) (some uncheckedLCB) outDir
  | "llvm" => writeBackendInputs src (some uncheckedLLVM) (some checkedLCB) outDir
  | "lcb" => writeBackendInputs src (some checkedLLVM) (some uncheckedLCB) outDir
  | _ =>
    IO.eprintln s!"emit-unchecked-after-admission: unknown mode {mode}"
    return 2

/-- The bytes of a file the operation needs: an absent one is its failure; one that cannot be read is
the emitter's (`CheckAnswer.present?`). -/
private def readRequiredBytes (context : String) (path : System.FilePath) : IO (Option ByteArray) := do
  let bytes? ← Concrete.CheckAnswer.present? (IO.FS.readBinFile path)
  if bytes?.isNone then IO.eprintln s!"{context}: no file {path}"
  return bytes?

private def readRequiredText (context : String) (path : System.FilePath) :
    IO (Option (ByteArray × String)) := do
  let some bytes ← readRequiredBytes context path | return none
  match String.fromUTF8? bytes with
  | some text => return some (bytes, text)
  | none =>
    IO.eprintln s!"{context}: {path} is not UTF-8"
    return none

private def readSingleLineFile (context : String) (path : System.FilePath) : IO (Option String) := do
  let some (_, text) ← readRequiredText context path | return none
  match text.splitOn "\n" with
  | [line, ""] => return some line
  | _ =>
    IO.eprintln s!"{context}: expected single newline-terminated line in {path}"
    return none

/-- The manifest's name for a trap kind. -/
private def fixtureTrapKind : ConcreteSpec.Core.TrapKind → String
  | .overflow => "arithmeticOverflow"
  | k => k.name

private def parseExpectedSites (spec : String) : Option (Option Nat) :=
  if spec == "-" then some none
  else spec.toNat?.map some

/-- The legacy reference: the elaborated addition sites and the subset admission discharges. -/
private structure AdmissionReference where
  allSites : List Elab.SourceSite
  discharged : List Elab.SourceSite
  residual : List Elab.SourceSite
  /-- The reference elaboration's located bindings, which name each statement's construct. -/
  located : ConcreteSpec.StageInterface.EarlyProgram
  /-- The reference Core program and its `Admission.check` tokens, in program order. -/
  program : Core.Program
  admitted : List Admission.Token
  tokens : Nat

private def admissionReference (context : String) (src : ConcreteSpec.StageInterface.Source) :
    IO (Option AdmissionReference) := do
  let ast ← match Parse.parseForDriver src with
    | .ok a => pure a
    | .error r => IO.eprintln s!"{context}: reference parse failed: {r.render}"; return none
  let core ← match Admission.prepareParsed .admission ast with
    | .ok c => pure c
    | .error r => IO.eprintln s!"{context}: reference elaboration failed: {r.render}"; return none
  let admitted ← match Admission.check core with
    | .ok a => pure a
    | .error r => IO.eprintln s!"{context}: Admission.check failed: {r.render}"; return none
  let allSites := core.sites
  let dischargedBindings := admitted.tokens.map (·.binding)
  unless dischargedBindings.eraseDups.length == dischargedBindings.length do
    IO.eprintln s!"{context}: duplicate binding in Admission.check tokens"
    return none
  unless dischargedBindings.all (fun v => allSites.any (fun s => s.binding == v)) do
    IO.eprintln s!"{context}: Admission.check token does not match any elaborated addition site"
    return none
  return some {
    allSites
    discharged := allSites.filter (fun s => dischargedBindings.contains s.binding)
    residual := allSites.filter (fun s => !(dischargedBindings.contains s.binding))
    located := core.located
    program := core.program
    admitted := admitted.tokens
    tokens := admitted.tokens.length }

/-- The registered admission evidence: `Admitted.discharges` from the CLI's source phase
(`Driver.sourcePhase`, the registered front end `Driver.front`). -/
private def registeredDischarges (src : ConcreteSpec.StageInterface.Source) :
    Except Refusal (ConcreteSpec.StageInterface.Discharges
      (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0)) :=
  (Driver.sourcePhase src).map (·.discharges)

private abbrev Slice0Discharges := ConcreteSpec.StageInterface.Discharges
  (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0)

private abbrev Slice0Discharge := ConcreteSpec.StageInterface.Discharge
  (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0)

/-- Equality of two ordered typed operand lists of Slice 0 discharges. -/
private def operandsEq
    (a b : List (ConcreteSpec.StageInterface.EarlyTy × ConcreteSpec.StageInterface.OperandRead)) : Bool :=
  decide (a = b)

/-- The typed operand read of a reference Core atom of a `u8` addition: a literal is its one
little-endian byte, a local is a field-free copy of the place with the local's number. -/
private def expectedOperand : Core.Atom →
    ConcreteSpec.StageInterface.EarlyTy × ConcreteSpec.StageInterface.OperandRead
  | .lit n => (.scalar (.int .u8), .literal [UInt8.ofNat n])
  | .var x => (.scalar (.int .u8), .copy ⟨x.id⟩ [])

/-- The operation identity of the reference statement binding `binding`, derived from the
source alone, independently of the registered front end and of every lowering output: its
operation ID is the statement's position in the reference elaboration, and its evidence key is
the key the identity scheme gives that statement's construct (`KeyConstruct.key`, a `binding`
root under the binding roots of the statements before it) in the standalone entry function
(`earlyEntry`). -/
private def expectedIdentity (ref : AdmissionReference) (binding : ConcreteSpec.Var) :
    Except String (ConcreteSpec.Core.SiteId × ConcreteSpec.Core.StableKey) := do
  let bindings := ref.located.bindings
  let some position := bindings.findIdx? (·.statement.x == binding)
    | throw s!"local {binding.id} is bound by no reference statement"
  let root (b : ConcreteSpec.StageInterface.LocatedBinding) : ConcreteSpec.Core.KeyConstruct :=
    ⟨.binding, b.name, []⟩
  let some b := bindings[position]?
    | throw s!"local {binding.id} has no reference statement at position {position}"
  let preceding := (bindings.take position).map root
  pure (⟨position⟩, ⟨.function ConcreteSpec.StageInterface.earlyEntry, (root b).key preceding⟩)

/-- The admission evidence expected for the admitted Core, derived independently of the
registered admission stage and of every lowering output: one entry per `Admission.check` token,
in token (program) order. The token's binding names its reference Core statement, whose addition
gives the ordered operands (`expectedOperand`), and its source identity
(`expectedIdentity`) gives the operation and its evidence key. The obligation is that
operation's safety obligation with discriminator 0 and the trap is overflow: a Slice 0 addition
has exactly that one condition. -/
private def expectedDischarges (ref : AdmissionReference) : Except String Slice0Discharges :=
  ref.admitted.mapM fun token => do
    let some stmt := ref.program.body.find? (·.x == token.binding)
      | throw s!"token for local {token.binding.id} names no reference statement"
    let .add l r := stmt.e
      | throw s!"token for local {token.binding.id} names a statement that is not an addition"
    let (operation, key) ← expectedIdentity ref token.binding
    pure (operation, [ConcreteSpec.StageInterface.Discharge.mk operation key
      ⟨operation, .safety, 0⟩ .overflow [expectedOperand l, expectedOperand r]])

/-- Check a registered unchecked trap table against the source identities, separately from
the admission evidence: every elaborated addition site has at least one entry at its operator
span, and each such entry's origin carries the site's independently derived operation ID and
evidence key (`expectedIdentity`). `none` on a match, otherwise the first difference. -/
private def uncheckedIdentityMismatch (ref : AdmissionReference) (unchecked : Interfaces.TrapTable) :
    Option String :=
  ref.allSites.findSome? fun site =>
    match expectedIdentity ref site.binding with
    | .error reason => some reason
    | .ok (operation, key) =>
      match unchecked.toList.filter (siteMatchesEntry site) with
      | [] => some s!"local {site.binding.id} has no registered unchecked trap-table entry"
      | entries => entries.findSome? fun entry =>
        if entry.origin.operation != operation then
          some s!"local {site.binding.id}: unchecked trap-table operation {entry.origin.operation.id}, expected {operation.id}"
        else if entry.origin.evidenceKey != key then
          some s!"local {site.binding.id}: unchecked trap-table evidence key differs from the source identity"
        else none

/-- Compare the registered admission evidence with the expectation, as full ordered lists of
operation groups and, within each group, of every field of each discharge (operation, key,
obligation, trap, ordered typed operands). `none` on a match, otherwise the first difference. -/
private def dischargesMismatch (discharges expected : Slice0Discharges) : Option String :=
  if discharges.length != expected.length then
    some s!"{discharges.length} operation group(s), expected {expected.length}"
  else
    (List.zip (List.range discharges.length) (List.zip discharges expected)).findSome?
      fun (i, (site, group), (site', group')) =>
        if site != site' then some s!"group {i} is keyed by operation {site.id}, expected {site'.id}"
        else if group.length != group'.length then
          some s!"group {i} has {group.length} discharge(s), expected {group'.length}"
        else (List.zip group group').findSome? fun (d, d') =>
          if d.operation != d'.operation then some s!"group {i}: discharge operation {d.operation.id}, expected {d'.operation.id}"
          else if d.key != d'.key then some s!"group {i}: discharge key differs"
          else if d.obligation != d'.obligation then some s!"group {i}: discharge obligation differs"
          else if d.trap != d'.trap then some s!"group {i}: discharge trap differs"
          else if !operandsEq d.operands d'.operands then some s!"group {i}: discharge operands differ"
          else none

/-- The BIR oracle on the BIR carrier of a registered run: the carrier is `BIR.WF`
(`Driver.carriers_bir_wf`), its evaluation by `BIR.Evaluate.evaluate` is an execution of
`Interfaces.BIR.Execution` (`BIR.Evaluate.evaluate_sound`) that must give the expected
observation, and its result word (`BIR.Evaluate.resultWord`) must be `word`, LCB's evaluator's
word on the same run's body. -/
private def birOracle {profile : Interfaces.Profile} (relPath : String)
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile)
    (word : BitVec 32) (expectedStatus : Nat) (expectedStderr : ByteArray)
    (trap : Option (String × Nat)) : IO UInt32 := do
  let birGot ← match Concrete.BIR.Evaluate.evaluate bir 100000 with
    | .ok o => pure o
    | .error e => IO.eprintln s!"verify-observation: {relPath}: BIR evaluator refused: {repr e}"; return 1
  match trap, birGot with
  | none, .returned actual bytes =>
    if actual.toNat != expectedStatus then
      IO.eprintln s!"verify-observation: {relPath}: BIR exit status mismatch: expected {expectedStatus}, observed {actual}"
      return 10
    unless bytes.isEmpty do
      IO.eprintln s!"verify-observation: {relPath}: BIR exit wrote stderr"; return 16
  | some (expectedKind, expectedIndex), .trapped _ kind site bytes =>
    let some slot := Concrete.BIR.Evaluate.trapSlot bir kind site
      | IO.eprintln s!"verify-observation: {relPath}: BIR trap site names no unique trap-table entry"; return 10
    if slot != expectedIndex then
      IO.eprintln s!"verify-observation: {relPath}: BIR trap index mismatch: expected {expectedIndex}, observed {slot}"
      return 11
    if fixtureTrapKind kind != expectedKind then
      IO.eprintln s!"verify-observation: {relPath}: BIR trap kind mismatch at index {slot}: expected {expectedKind}, observed {fixtureTrapKind kind}"
      return 12
    if bytes.data != expectedStderr.data then
      IO.eprintln s!"verify-observation: {relPath}: BIR trap stderr mismatch at index {slot}"
      return 16
  | _, _ =>
    IO.eprintln s!"verify-observation: {relPath}: BIR execution observed another outcome"
    return 10
  unless Concrete.BIR.Evaluate.resultWord bir birGot == some word do
    IO.eprintln s!"verify-observation: {relPath}: LCB evaluator returned {word}, BIR result word is {Concrete.BIR.Evaluate.resultWord bir birGot}"
    return 1
  return 0

/-- Replace every returned operand of a BIR program by the one-byte literal `value`. -/
private def birReturnLiteral {profile : Interfaces.Profile} (value : UInt8)
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) :
    Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile :=
  { bir with functions := List.map (fun (fn, locals, graph) =>
      (fn, locals, { graph with blocks := graph.blocks.map fun block =>
        match block.ending with
        | .ret (some ⟨ty, _⟩) => { block with ending := .ret (some ⟨ty, .literal ⟨[value]⟩⟩) }
        | _ => block })) bir.functions }

/-- The overflow-checked additions (`addWithOverflow`) in the lowered bodies of a BIR carrier. -/
private def birOvfCount {profile : Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) : Nat :=
  (List.map (fun (_, blocks) => (List.map (fun (_, body) => (List.filter (fun op =>
      match op with
      | .located _ (.addWithOverflow ..) => true
      | _ => false) body).length) blocks).sum)
    (bir.regView (language := ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0)).bodies).sum

/-- The trap terminators of a BIR carrier. -/
private def birTrapCount {profile : Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) : Nat :=
  (List.map (fun (_, _, graph) => (graph.blocks.toList.filter fun block =>
    match block.ending with
    | .trap _ => true
    | _ => false).length) bir.functions).sum

/-- The registered BIR carrier keeps exactly `n` overflow checks: `n` `addWithOverflow`
additions, `n` trap terminators and `n` trap-table sites. -/
private def birChecksExact {profile : Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) (n : Nat) : Bool :=
  birOvfCount bir == n && birTrapCount bir == n && bir.sites.size == n

/-- Verify a checked publication directory against the reference admission's discharged set
and the registered checked route (`Driver.build`) emitted independently here. -/
private def verifyChecked (relPath srcPath pubDir targetName backend : String) : IO UInt32 := do
  unless ← checkDerivedMarkers do return 4
  let some src ← loadSource "verify-checked" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName
    | IO.eprintln s!"verify-checked: unknown LCB target {targetName}"; return 4
  let some ref ← admissionReference "verify-checked" src | return 1
  let allSites := ref.allSites
  let dischargedSites := ref.discharged
  let residualSites := ref.residual

  -- The registered unchecked route keeps every discharged site in its trap table.
  let uncheckedOut ← match registeredLCB .unchecked target src with
    | .ok o => pure o
    | .error r => IO.eprintln s!"verify-checked: registered unchecked baseline failed: {r.render}"; return 1
  let dischargedEntries := uncheckedOut.sites.toList.filter
    (fun e => dischargedSites.any (fun s => siteMatchesEntry s e))
  unless dischargedEntries.length == dischargedSites.length do
    IO.eprintln s!"verify-checked: expected {dischargedSites.length} discharged site(s) in registered unchecked baseline, found {dischargedEntries.length}"
    return 1
  let some dischargedLines := dischargedEntries.mapM (·.diagnosticLine src.project)
    | IO.eprintln "verify-checked: registered unchecked baseline has an unresolvable trap site"; return 1

  -- The registered admission evidence is the independently computed `Admission.check` evidence.
  let discharges ← match registeredDischarges src with
    | .ok d => pure d
    | .error r => IO.eprintln s!"verify-checked: registered source phase failed: {r.render}"; return 1
  let expected ← match expectedDischarges ref with
    | .ok e => pure e
    | .error reason => IO.eprintln s!"verify-checked: no admission-evidence expectation: {reason}"; return 1
  if let some reason := dischargesMismatch discharges expected then
    IO.eprintln s!"verify-checked: registered Admitted.discharges differ from Admission.check: {reason}"
    return 1
  -- Separately, the registered unchecked trap table carries the same source identities.
  if let some reason := uncheckedIdentityMismatch ref uncheckedOut.sites then
    IO.eprintln s!"verify-checked: registered unchecked trap table differs from the source identities: {reason}"
    return 1

  -- The registered checked route keeps exactly the residual sites.
  let checkedLCB ← match registeredLCB .checked target src with
    | .ok o => pure o
    | .error r => IO.eprintln s!"verify-checked: registered checked LCB route failed: {r.render}"; return 1
  let checkedLLVM ← match registeredLLVM .checked target src with
    | .ok o => pure o
    | .error r => IO.eprintln s!"verify-checked: registered checked LLVM route failed: {r.render}"; return 1
  for (name, sites) in [("LCB", checkedLCB.sites), ("LLVM", checkedLLVM.sites)] do
    unless sites.size == residualSites.length &&
        residualSites.all (fun s => sites.any (siteMatchesEntry s)) do
      IO.eprintln s!"verify-checked: registered checked {name} trap table has {sites.size} site(s), expected the {residualSites.length} residual site(s) ({dischargedSites.length} discharged)"
      return 1
    if sites.any (fun e => dischargedSites.any (fun s => siteMatchesEntry s e)) then
      IO.eprintln s!"verify-checked: registered checked {name} trap table retained a site discharged by admission"
      return 1
  unless diagnosticLines src checkedLCB.sites == diagnosticLines src checkedLLVM.sites &&
      (diagnosticLines src checkedLCB.sites).isSome do
    IO.eprintln "verify-checked: registered checked LLVM and LCB trap tables render different diagnostics"
    return 1
  unless lcbTrapSlotsExact checkedLCB.body residualSites.length do
    IO.eprintln s!"verify-checked: registered checked LCB body returns trap slots {lcbTrapReturnSlots checkedLCB.body}, expected each of the {residualSites.length} residual slot(s) once"
    return 1
  -- The checked run's BIR carrier (`BIR.WF` by `Driver.carriers_bir_wf`) keeps exactly the
  -- residual overflow checks.
  let checkedCarriers ← match registeredLCBCarriers .checked target src with
    | .ok c => pure c
    | .error r => IO.eprintln s!"verify-checked: registered checked carriers failed: {r.render}"; return 1
  unless birChecksExact checkedCarriers.bir residualSites.length do
    IO.eprintln s!"verify-checked: admitted BIR has addWithOverflow={birOvfCount checkedCarriers.bir}, trap={birTrapCount checkedCarriers.bir}, sites={checkedCarriers.bir.sites.size}, expected {residualSites.length} residual site(s) ({dischargedSites.length} discharged)"
    return 1

  let dir := System.FilePath.mk pubDir
  let mut passed := true
  if backend != "lcb" then
    match ← readRequiredText "verify-checked" (dir / "component.ll"),
          ← readRequiredText "verify-checked" (dir / "launcher.ll") with
    | some (compBytes, pubComp), some (launchBytes, pubLaunch) =>
      let ovfCalls := countLLVMOverflowCalls pubComp
      let ovfDecls := countLLVMOverflowDecls pubComp
      if ovfCalls != residualSites.length then
        IO.eprintln s!"verify-checked: published component.ll has {ovfCalls} overflow intrinsic call(s), expected {residualSites.length} (admission discharged {dischargedSites.length} of {allSites.length} site(s))"
        passed := false
      if residualSites.isEmpty && ovfDecls != 0 then
        IO.eprintln s!"verify-checked: published component.ll declares {ovfDecls} overflow intrinsic(s) despite all {dischargedSites.length} site(s) being discharged"
        passed := false
      let launchSites := countLLVMSiteGlobals pubLaunch
      if launchSites != residualSites.length then
        IO.eprintln s!"verify-checked: published launcher.ll has {launchSites} trap site(s), expected {residualSites.length} (admission discharged {dischargedSites.length} of {allSites.length} site(s))"
        passed := false
      for line in dischargedLines do
        if hasSubstr pubLaunch (llvmConstantBytesToken line.toUTF8) then
          IO.eprintln s!"verify-checked: published launcher.ll retained discharged trap diagnostic {line.trimAscii}"
          passed := false
      unless compBytes == checkedLLVM.bytesAt .component do
        IO.eprintln "verify-checked: published component.ll differs from independently emitted checked LLVM component"
        passed := false
      unless launchBytes == checkedLLVM.bytesAt .launcher do
        IO.eprintln "verify-checked: published launcher.ll differs from independently emitted checked LLVM launcher"
        passed := false
    | _, _ => passed := false

  if backend != "llvm" then
    match ← readRequiredText "verify-checked" (dir / "lcb_body.s"),
          ← readRequiredText "verify-checked" (dir / "lcb_rt.ssa") with
    | some (bodyBytes, _), some (rtBytes, pubRt) =>
      let lcbSites := countQBESiteGlobals pubRt
      if lcbSites != residualSites.length then
        IO.eprintln s!"verify-checked: published lcb_rt.ssa has {lcbSites} trap site(s), expected {residualSites.length} (admission discharged {dischargedSites.length} of {allSites.length} site(s))"
        passed := false
      for line in dischargedLines do
        if hasSubstr pubRt (Runtime.qbeBytes line) then
          IO.eprintln s!"verify-checked: published lcb_rt.ssa retained discharged trap diagnostic {line.trimAscii}"
          passed := false
      let expectedAsm ← match assembleLCB checkedLCB with
        | .ok asm => pure asm
        | .error r => IO.eprintln s!"verify-checked: checked LCB assemble failed: {r.render}"; return 1
      unless rtBytes == checkedLCB.runtimeInput do
        IO.eprintln "verify-checked: published lcb_rt.ssa differs from independently emitted checked LCB runtime"
        passed := false
      unless bodyBytes == expectedAsm.toUTF8 do
        IO.eprintln "verify-checked: published lcb_body.s differs from independently emitted checked LCB body"
        passed := false
    | _, _ => passed := false
  return if passed then 0 else 1

private def verifyUnchecked (relPath srcPath stageDir targetName backend expectedSitesSpec : String) : IO UInt32 := do
  unless ← checkDerivedMarkers do return 4
  let some fixedSites := parseExpectedSites expectedSitesSpec
    | IO.eprintln s!"verify-unchecked: invalid expected site count {expectedSitesSpec}"; return 2
  let some src ← loadSource "verify-unchecked" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName
    | IO.eprintln s!"verify-unchecked: unknown LCB target {targetName}"; return 4
  let ast ← match Parse.parseForDriver src with
    | .ok a => pure a
    | .error r => IO.eprintln s!"verify-unchecked: parse failed: {r.render}"; return 1
  let core ← match Admission.prepareParsed .eligibility ast with
    | .ok c => pure c
    | .error r => IO.eprintln s!"verify-unchecked: elab failed: {r.render}"; return 1
  let elaboratedSites := core.sites.length
  let expectedSites ← match fixedSites with
    | some n =>
      if elaboratedSites != n then
        IO.eprintln s!"verify-unchecked: {relPath}: elaborated {elaboratedSites} site(s), expected fixed site count {n}"
        return 1
      pure n
    | none => pure elaboratedSites
  -- The unchecked run's BIR carrier (`BIR.WF` by `Driver.carriers_bir_wf`) keeps every
  -- elaborated overflow check.
  let uncheckedCarriers ← match registeredLCBCarriers .unchecked target src with
    | .ok c => pure c
    | .error r => IO.eprintln s!"verify-unchecked: registered unchecked carriers failed: {r.render}"; return 1
  unless birChecksExact uncheckedCarriers.bir expectedSites do
    IO.eprintln s!"verify-unchecked: {relPath}: unchecked BIR has sites={uncheckedCarriers.bir.sites.size}, addWithOverflow={birOvfCount uncheckedCarriers.bir}, trap={birTrapCount uncheckedCarriers.bir}, expected {expectedSites}"
    return 1
  let dir := System.FilePath.mk stageDir
  if backend != "lcb" then
    let out ← match registeredLLVM .unchecked target src with
      | .ok o => pure o
      | .error r => IO.eprintln s!"verify-unchecked: registered unchecked LLVM route failed: {r.render}"; return 1
    unless out.sites.size == expectedSites &&
        core.sites.all (fun s => out.sites.any (siteMatchesEntry s)) do
      IO.eprintln s!"verify-unchecked: {relPath}: registered unchecked LLVM trap table has {out.sites.size} site(s), expected the {expectedSites} elaborated site(s)"
      return 1
    let some (compBytes, stageComp) ← readRequiredText "verify-unchecked" (dir / "component.ll") | return 1
    let some (launchBytes, stageLaunch) ← readRequiredText "verify-unchecked" (dir / "launcher.ll") | return 1
    let ovfCalls := countLLVMOverflowCalls stageComp
    let launchSites := countLLVMSiteGlobals stageLaunch
    unless ovfCalls == expectedSites && launchSites == expectedSites do
      IO.eprintln s!"verify-unchecked: LLVM stage has {ovfCalls} overflow call(s) and {launchSites} trap site(s), expected {expectedSites}"
      return 1
    unless compBytes == out.bytesAt .component && launchBytes == out.bytesAt .launcher do
      IO.eprintln "verify-unchecked: LLVM stage differs from independently emitted unchecked inputs"
      return 1
  if backend != "llvm" then
    let out ← match registeredLCB .unchecked target src with
      | .ok o => pure o
      | .error r => IO.eprintln s!"verify-unchecked: registered unchecked LCB route failed: {r.render}"; return 1
    unless out.sites.size == expectedSites &&
        core.sites.all (fun s => out.sites.any (siteMatchesEntry s)) &&
        lcbTrapSlotsExact out.body expectedSites do
      IO.eprintln s!"verify-unchecked: {relPath}: registered unchecked LCB output has sites={out.sites.size}, trap-return slots={lcbTrapReturnSlots out.body}, expected {expectedSites}"
      return 1
    let some (bodyBytes, _) ← readRequiredText "verify-unchecked" (dir / "lcb_body.s") | return 1
    let some (rtBytes, stageRt) ← readRequiredText "verify-unchecked" (dir / "lcb_rt.ssa") | return 1
    let lcbSites := countQBESiteGlobals stageRt
    unless lcbSites == expectedSites do
      IO.eprintln s!"verify-unchecked: LCB stage has {lcbSites} trap site(s), expected {expectedSites}"
      return 1
    let expectedAsm ← match assembleLCB out with
      | .ok asm => pure asm
      | .error r => IO.eprintln s!"verify-unchecked: LCB assemble failed: {r.render}"; return 1
    unless rtBytes == out.runtimeInput && bodyBytes == expectedAsm.toUTF8 do
      IO.eprintln "verify-unchecked: LCB stage differs from independently emitted unchecked inputs"
      return 1
  return 0

private def verifyObservation (route relPath srcPath expectDir targetName : String) : IO UInt32 := do
  let dir := System.FilePath.mk expectDir
  let some expectKind ← readSingleLineFile "verify-observation" (dir / "expect_kind") | return 2
  let some statusStr ← readSingleLineFile "verify-observation" (dir / "status") | return 2
  let some expectedStatus := statusStr.toNat?
    | IO.eprintln s!"verify-observation: invalid expected status {statusStr}"; return 2
  if expectedStatus > 255 then
    IO.eprintln s!"verify-observation: expected status {expectedStatus} out of range"
    return 2
  let expectedStderr ← IO.FS.readBinFile (dir / "stderr")
  let some src ← loadSource "verify-observation" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName
    | IO.eprintln s!"verify-observation: unknown LCB target {targetName}"; return 2
  let some r := parseRoute route
    | IO.eprintln s!"verify-observation: unknown route {route}"; return 2
  -- Independent reference: the Core evaluator on the legacy front end's program.
  let ast ← match Parse.parseForDriver src with
    | .ok a => pure a
    | .error e => IO.eprintln s!"verify-observation: parse failed for {relPath}: {e.render}"; return 1
  let purpose : ConcreteSpec.StageInterface.SurfacePreparation.Purpose :=
    if r == .checked then .admission else .eligibility
  let core ← match Admission.prepareParsed purpose ast with
    | .ok c => pure c
    | .error e => IO.eprintln s!"verify-observation: elab failed for {relPath}: {e.render}"; return 1
  if r == .checked then
    if let .error e := Admission.check core then
      IO.eprintln s!"verify-observation: reference admission failed for {relPath}: {e.render}"
      return 1
  let coreProg := Core.toCore core.program
  let coreGot := Core.run coreProg (coreProg.body.length + 1)
  -- Artifacts under test: the registered route's outputs.
  let carriers ← match registeredLCBCarriers r target src with
    | .ok c => pure c
    | .error e => IO.eprintln s!"verify-observation: registered {route} LCB route failed for {relPath}: {e.render}"; return 1
  let lcbOut := carriers.output
  let llvmOut ← match registeredLLVM r target src with
    | .ok o => pure o
    | .error e => IO.eprintln s!"verify-observation: registered {route} LLVM route failed for {relPath}: {e.render}"; return 1
  let some lines := diagnosticLines src lcbOut.sites
    | IO.eprintln s!"verify-observation: {relPath}: registered trap table has an unresolvable site"; return 1
  unless diagnosticLines src llvmOut.sites == some lines do
    IO.eprintln s!"verify-observation: {relPath}: registered LLVM and LCB trap tables render different diagnostics"
    return 1
  let some word := evalLCBWord lcbOut.body 100000
    | IO.eprintln s!"verify-observation: {relPath}: registered LCB body did not return a word"; return 1
  let observed := LCBWordLemmas.decodeReturnWord word
  match expectKind with
  | "exit" =>
    if (← (dir / "trap_kind").pathExists) || (← (dir / "trap_index").pathExists) then
      IO.eprintln s!"verify-observation: {relPath}: exit expectation unexpectedly contains trap metadata"
      return 2
    unless expectedStderr.isEmpty do
      IO.eprintln s!"verify-observation: {relPath}: exit expectation has nonempty stderr"
      return 16
    match observed with
    | .exit actual =>
      if actual.toNat != expectedStatus then
        IO.eprintln s!"verify-observation: {relPath}: registered exit status mismatch: expected {expectedStatus}, observed {actual}"
        return 10
    | .trap slot =>
      IO.eprintln s!"verify-observation: {relPath}: expected registered exit {expectedStatus}, observed trap slot {slot}"
      return 10
    unless (match coreGot with | .done (.returned code) => code.val == expectedStatus | _ => false) do
      IO.eprintln s!"verify-observation: {relPath}: Core outcome mismatch: expected exit {expectedStatus}, observed {repr coreGot}"
      return 10
    birOracle relPath carriers.bir word expectedStatus expectedStderr none
  | "trap" =>
    if route == "checked" then
      IO.eprintln s!"verify-observation: {relPath}: trap expectation cannot succeed on checked route"
      return 10
    if expectedStatus != 134 then
      IO.eprintln s!"verify-observation: {relPath}: trap expectation must have status 134, got {expectedStatus}"
      return 2
    let some expectedTrapKind ← readSingleLineFile "verify-observation" (dir / "trap_kind") | return 2
    let some expectedIndexStr ← readSingleLineFile "verify-observation" (dir / "trap_index") | return 2
    let some expectedIndex := expectedIndexStr.toNat?
      | IO.eprintln s!"verify-observation: {relPath}: invalid expected trap_index {expectedIndexStr}"; return 2
    match observed with
    | .trap actualIndex =>
      if actualIndex != expectedIndex then
        IO.eprintln s!"verify-observation: {relPath}: registered trap index mismatch: expected {expectedIndex}, observed {actualIndex}"
        return 11
      let some entry := lcbOut.sites[actualIndex]?
        | IO.eprintln s!"verify-observation: {relPath}: registered LCB body trapped at out-of-bounds index {actualIndex} (sites={lcbOut.sites.size})"; return 10
      if fixtureTrapKind entry.kind != expectedTrapKind then
        IO.eprintln s!"verify-observation: {relPath}: registered trap kind mismatch at index {actualIndex}: expected {expectedTrapKind}, observed {fixtureTrapKind entry.kind}"
        return 12
      match coreGot with
      | .done (.trapped coreKind _) =>
        if fixtureTrapKind coreKind != expectedTrapKind then
          IO.eprintln s!"verify-observation: {relPath}: Core trap kind mismatch: expected {expectedTrapKind}, observed {fixtureTrapKind coreKind}"
          return 12
      | _ =>
        IO.eprintln s!"verify-observation: {relPath}: expected Core trap {expectedTrapKind}, observed {repr coreGot}"
        return 10
      let some line := lines[actualIndex]?
        | IO.eprintln s!"verify-observation: {relPath}: no diagnostic for registered trap index {actualIndex}"; return 10
      if line.toUTF8.data != expectedStderr.data then
        IO.eprintln s!"verify-observation: {relPath}: registered trap stderr mismatch at index {actualIndex}"
        return 16
      birOracle relPath carriers.bir word expectedStatus expectedStderr (some (expectedTrapKind, expectedIndex))
    | .exit actual =>
      IO.eprintln s!"verify-observation: {relPath}: expected registered trap {expectedTrapKind} at index {expectedIndex}, observed exit {actual}"
      return 10
  | _ =>
    IO.eprintln s!"verify-observation: {relPath}: unknown expect_kind {expectKind}"
    return 2

/-- Negative control of the BIR oracle: the registered carrier passes it, while another
LCB word (only the result-word comparison fails, 1), a carrier returning another literal (10)
and another expected trap slot (11) are refused. -/
private def controlBIROracle (route relPath srcPath expectDir targetName : String) : IO UInt32 := do
  let dir := System.FilePath.mk expectDir
  let some expectKind ← readSingleLineFile "control-bir-oracle" (dir / "expect_kind") | return 2
  let some statusStr ← readSingleLineFile "control-bir-oracle" (dir / "status") | return 2
  let some status := statusStr.toNat? | return 2
  let stderr ← IO.FS.readBinFile (dir / "stderr")
  let some src ← loadSource "control-bir-oracle" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName | return 2
  let some r := parseRoute route | return 2
  let .ok carriers := registeredLCBCarriers r target src
    | IO.eprintln s!"control-bir-oracle: registered {route} run refused"; return 1
  let some word := evalLCBWord carriers.output.body 100000
    | IO.eprintln "control-bir-oracle: registered LCB body did not return a word"; return 1
  let trap ← if expectKind == "trap" then do
      let some kind ← readSingleLineFile "control-bir-oracle" (dir / "trap_kind") | return 2
      let some indexStr ← readSingleLineFile "control-bir-oracle" (dir / "trap_index") | return 2
      let some index := indexStr.toNat? | return 2
      pure (some (kind, index))
    else pure none
  unless (← birOracle relPath carriers.bir word status stderr trap) == 0 do
    IO.eprintln "control-bir-oracle: the registered carrier fails the oracle"; return 1
  match trap with
  | none =>
    let other := (status + 1) % 256
    unless (← birOracle relPath carriers.bir (LCBWordLemmas.exitWordBits other) status stderr none) == 1 do
      IO.eprintln "control-bir-oracle: another LCB word was accepted"; return 1
    unless (← birOracle relPath (birReturnLiteral (UInt8.ofNat other) carriers.bir) word status stderr none) == 10 do
      IO.eprintln "control-bir-oracle: a carrier returning another literal was accepted"; return 1
  | some (kind, index) =>
    unless (← birOracle relPath carriers.bir (LCBWordLemmas.trapWordBits (index + 1)) status stderr trap) == 1 do
      IO.eprintln "control-bir-oracle: another LCB trap word was accepted"; return 1
    unless (← birOracle relPath carriers.bir word status stderr (some (kind, index + 1))) == 11 do
      IO.eprintln "control-bir-oracle: another expected trap slot was accepted"; return 1
  return 0

/-- Negative control of the admission-evidence comparison: on a source whose admission
discharges a site, the registered checked trap tables keep exactly the residual sites, the
registered evidence equals the independent expectation (`expectedDischarges`) and the registered
unchecked trap table carries the source identities (`uncheckedIdentityMismatch`). Evidence with a
dropped, renamed or duplicated operation is refused although the trap tables still agree, and so
is evidence whose payload alone differs (another evidence key, obligation discriminator or
operand order or literal) while every operation ID, the trap kind and the trap tables are kept.
A shared origin regression (the same wrong evidence key, or the same wrong operation ID, in the
admission evidence and in the unchecked trap table), which an expectation read from that table
accepts, fails both the evidence comparison and the trap-table check. -/
private def controlAdmissionEvidence (relPath srcPath targetName : String) : IO UInt32 := do
  let some src ← loadSource "control-admission-evidence" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName | return 2
  let some ref ← admissionReference "control-admission-evidence" src | return 1
  let .ok uncheckedOut := registeredLCB .unchecked target src | return 1
  let .ok expected := expectedDischarges ref
    | IO.eprintln "control-admission-evidence: no admission-evidence expectation"; return 1
  if let some reason := uncheckedIdentityMismatch ref uncheckedOut.sites then
    IO.eprintln s!"control-admission-evidence: registered unchecked trap table refused: {reason}"; return 1
  let .ok checkedLCB := registeredLCB .checked target src | return 1
  let .ok checkedLLVM := registeredLLVM .checked target src | return 1
  let tablesAgree := [checkedLCB.sites, checkedLLVM.sites].all fun sites =>
    sites.size == ref.residual.length && ref.residual.all (fun s => sites.any (siteMatchesEntry s)) &&
      !sites.any (fun e => ref.discharged.any (fun s => siteMatchesEntry s e))
  unless tablesAgree do
    IO.eprintln "control-admission-evidence: registered checked trap tables do not keep exactly the residual sites"; return 1
  let .ok discharges := registeredDischarges src | return 1
  let some (site, group) := List.head? discharges
    | IO.eprintln "control-admission-evidence: admission discharged no site; the control would be vacuous"; return 1
  let some d := group.head?
    | IO.eprintln "control-admission-evidence: the first discharge group is empty"; return 1
  if let some reason := dischargesMismatch discharges expected then
    IO.eprintln s!"control-admission-evidence: registered evidence refused: {reason}"; return 1
  let renamed : ConcreteSpec.Core.SiteId := ⟨(List.map (·.1.id) discharges).foldl max 0 + 1⟩
  let structural := [
    ("dropped", List.drop 1 discharges),
    ("renamed", (renamed, group.map ({ · with operation := renamed })) :: List.drop 1 discharges),
    ("duplicated", (site, group) :: discharges)]
  for (name, evidence) in structural do
    if (dischargesMismatch evidence expected).isNone then
      IO.eprintln s!"control-admission-evidence: {name} evidence accepted"; return 1
  -- Payload-only changes to the first discharge: the operation, trap and group key stay.
  let bump : ConcreteSpec.StageInterface.EarlyTy × ConcreteSpec.StageInterface.OperandRead →
      ConcreteSpec.StageInterface.EarlyTy × ConcreteSpec.StageInterface.OperandRead
    | (ty, .literal (b :: bs)) => (ty, .literal ((b + 1) :: bs))
    | (ty, .copy place fields) => (ty, .copy ⟨place.id + 1⟩ fields)
    | other => other
  let keyed : ConcreteSpec.Core.StableKey :=
    { d.key with relative := ⟨d.key.relative.path ++ d.key.relative.path.take 1⟩ }
  let payload := [
    ("another evidence key", { d with key := keyed }),
    ("another obligation", { d with obligation := { d.obligation with discriminator := d.obligation.discriminator + 1 } }),
    ("swapped operands", { d with operands := d.operands.reverse }),
    ("another operand", { d with operands := match d.operands with
      | o :: rest => bump o :: rest
      | [] => [] })]
  for (name, d') in payload do
    unless d'.operation == d.operation && d'.trap == d.trap do
      IO.eprintln s!"control-admission-evidence: {name}: the perturbation changed the operation or trap"; return 1
    if d'.key == d.key && d'.obligation == d.obligation && operandsEq d'.operands d.operands then
      IO.eprintln s!"control-admission-evidence: {name}: the perturbation left the payload unchanged; the control would be vacuous"; return 1
    let evidence := (site, d' :: group.drop 1) :: List.drop 1 discharges
    unless List.map (·.1) evidence == List.map (·.1) discharges do
      IO.eprintln s!"control-admission-evidence: {name}: the perturbation changed the operation keys"; return 1
    if (dischargesMismatch evidence expected).isNone then
      IO.eprintln s!"control-admission-evidence: {name} evidence accepted"; return 1
  -- A shared origin regression: the same wrong identity for the first discharged operation in
  -- the registered admission evidence and in the registered unchecked trap table. An
  -- expectation that took the identity from that table (`fromTable`, the retired oracle)
  -- accepts it; the source-derived expectation and the separate trap-table check refuse it.
  let fromTable (table : Interfaces.TrapTable) : Option Slice0Discharges :=
    expected.mapM fun (_, group) => do
      let d ← group.head?
      let some site := ref.allSites.find? (fun s =>
          (expectedIdentity ref s.binding).toOption.map (·.1) == some d.operation)
        | none
      let entry ← table.toList.find? (siteMatchesEntry site)
      let op := entry.origin.operation
      let copied : Slice0Discharge := ⟨op, entry.origin.evidenceKey, ⟨op, d.obligation.kind,
        d.obligation.discriminator⟩, d.trap, d.operands⟩
      pure (op, [copied])
  unless (fromTable uncheckedOut.sites).any (fun e => (dischargesMismatch discharges e).isNone) do
    IO.eprintln "control-admission-evidence: the table-derived expectation refuses the registered evidence; the regression control would be vacuous"; return 1
  let regressions : List (String × (Interfaces.TrapEntry → Interfaces.TrapEntry) ×
      (Slice0Discharge → Slice0Discharge) ×
      ConcreteSpec.Core.SiteId) := [
    ("shared evidence-key regression",
      fun e => if e.origin.operation == d.operation then
        { e with origin := { e.origin with evidenceKey := keyed } } else e,
      fun x => { x with key := keyed }, site),
    ("shared operation-ID regression",
      fun e => if e.origin.operation == d.operation then
        { e with origin := { e.origin with operation := renamed } } else e,
      fun x => { x with operation := renamed, obligation := { x.obligation with site := renamed } },
      renamed)]
  for (name, onEntry, onDischarge, groupKey) in regressions do
    let table := uncheckedOut.sites.map onEntry
    if table.toList.map (·.origin) == uncheckedOut.sites.toList.map (·.origin) then
      IO.eprintln s!"control-admission-evidence: {name}: the trap table is unchanged; the control would be vacuous"; return 1
    let evidence := (groupKey, onDischarge d :: group.drop 1) :: List.drop 1 discharges
    unless (fromTable table).any (fun e => (dischargesMismatch evidence e).isNone) do
      IO.eprintln s!"control-admission-evidence: {name}: the table-derived expectation refuses it; the control would not isolate the shared regression"; return 1
    if (dischargesMismatch evidence expected).isNone then
      IO.eprintln s!"control-admission-evidence: {name}: admission evidence accepted"; return 1
    if (uncheckedIdentityMismatch ref table).isNone then
      IO.eprintln s!"control-admission-evidence: {name}: unchecked trap table accepted"; return 1
  return 0

private def verifyRouteSeparation (relPath srcPath checkedDir uncheckedDir targetName : String) : IO UInt32 := do
  let rc1 ← verifyChecked relPath srcPath checkedDir targetName "both"
  if rc1 != 0 then return rc1
  let rc2 ← verifyUnchecked relPath srcPath uncheckedDir targetName "both" "-"
  if rc2 != 0 then return rc2
  let some src ← loadSource "verify-separation" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName | return 1
  let some ref ← admissionReference "verify-separation" src | return 1
  let .ok checkedOut := registeredLCB .checked target src | return 1
  let .ok uncheckedOut := registeredLCB .unchecked target src | return 1
  if ref.tokens == 0 || checkedOut.sites.size >= uncheckedOut.sites.size then
    IO.eprintln "verify-separation: admission discharged 0 sites; route separation would be vacuous"
    return 1
  let cDir := System.FilePath.mk checkedDir
  let uDir := System.FilePath.mk uncheckedDir
  for name in ["component.ll", "launcher.ll", "lcb_body.s", "lcb_rt.ssa"] do
    let cBytes ← IO.FS.readBinFile (cDir / name)
    let uBytes ← IO.FS.readBinFile (uDir / name)
    if cBytes == uBytes then
      IO.eprintln s!"verify-separation: checked and unchecked {name} are identical despite {ref.tokens} discharged site(s)"
      return 1
  return 0

private def siteLine (relPath srcPath idxStr outPath targetName : String) : IO UInt32 := do
  let some idx := idxStr.toNat?
    | IO.eprintln s!"site-line: invalid site index {idxStr}"; return 2
  let some src ← loadSource "site-line" relPath srcPath | return 1
  let some target := LCB.Target.ofName targetName
    | IO.eprintln s!"site-line: unknown LCB target {targetName}"; return 2
  let out ← match registeredLCB .unchecked target src with
    | .ok o => pure o
    | .error r => IO.eprintln s!"site-line: registered unchecked route failed: {r.render}"; return 1
  let some entry := out.sites[idx]?
    | IO.eprintln s!"site-line: site index {idx} out of range (size {out.sites.size})"; return 1
  let some line := entry.diagnosticLine src.project
    | IO.eprintln s!"site-line: site index {idx} has no diagnostic location"; return 1
  if outPath == "-" then
    IO.print line
  else
    IO.FS.writeFile outPath line
  return 0

/-- Emit a native LLVM module that writes the exact bytes of `stderrPath` to
fd 2 and terminates via `abort()` (raising SIGABRT). -/
private def emitSigabrtControl (stderrPath outDir : String) : IO UInt32 := do
  let msg ← IO.FS.readBinFile stderrPath
  let i32 := LLVM.TypeCode.integer .u32
  let i64 := LLVM.TypeCode.integer .u64
  let byte := LLVM.TypeCode.integer .u8
  let count : LLVM.Argument := .immediate (.natural (ConcreteSpec.Core.toBits .u64 (Int.ofNat msg.size)))
  let zero := LLVM.Argument.immediate (.natural 0)
  let items : List LLVM.Item :=
    [.constant .bad msg,
     .declare i64 .write [i32, .ptr, i64],
     .declare .void .abort [],
     .blank,
     .define true .void .writeAll [(.ptr, .p), (i64, .n)],
     .label .entry,
     .terminator (.branch .loop),
     .label .loop,
     .instruction (.phi .pp .ptr [(.local .p, .entry), (.local .np, .more)]),
     .instruction (.phi .nn i64 [(.local .n, .entry), (.local .rest, .more)]),
     .instruction (.compare .done .eq i64 (.local .nn) zero),
     .terminator (.cond .done .out .wr),
     .label .wr,
     .instruction (.call (some .k) i64 .write
       [(i32, .immediate (.natural 2)), (.ptr, .local .pp), (i64, .local .nn)]),
     .instruction (.compare .bad .sle i64 (.local .k) zero),
     .terminator (.cond .bad .out .more),
     .label .more,
     .instruction (.gep .np byte (.ptr, .local .pp) (i64, .local .k)),
     .instruction (.bin .rest .sub i64 (.local .nn) (.local .k)),
     .terminator (.branch .loop),
     .label .out,
     .terminator .retVoid,
     .endFunction,
     .blank,
     .define false i32 .main [],
     .label .entry,
     .instruction (.call none .void .writeAll [(.ptr, .global .bad), (i64, count)]),
     .instruction (.call none .void .abort []),
     .terminator .unreachable,
     .endFunction]
  let dir := System.FilePath.mk outDir
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "llvm.ll") (LLVM.render items)
  return 0

def dispatch (args : List String) : IO UInt32 := do
  match args with
  | ["emit", route, relPath, srcPath, outDir, targetName, backend] =>
    emitOne route relPath srcPath outDir targetName backend
  | ["emit-unchecked-after-admission", mode, relPath, srcPath, outDir, targetName] =>
    emitUncheckedAfterAdmission mode relPath srcPath outDir targetName
  | ["verify-checked", relPath, srcPath, pubDir, targetName, backend] =>
    verifyChecked relPath srcPath pubDir targetName backend
  | ["verify-unchecked", relPath, srcPath, stageDir, targetName, backend, expectedSitesSpec] =>
    verifyUnchecked relPath srcPath stageDir targetName backend expectedSitesSpec
  | ["verify-observation", route, relPath, srcPath, expectDir, targetName] =>
    verifyObservation route relPath srcPath expectDir targetName
  | ["verify-separation", relPath, srcPath, checkedDir, uncheckedDir, targetName] =>
    verifyRouteSeparation relPath srcPath checkedDir uncheckedDir targetName
  | ["site-line", relPath, srcPath, idxStr, outPath, targetName] =>
    siteLine relPath srcPath idxStr outPath targetName
  | ["emit-sigabrt", stderrPath, outDir] =>
    emitSigabrtControl stderrPath outDir
  | ["control-bir-oracle", route, relPath, srcPath, expectDir, targetName] =>
    controlBIROracle route relPath srcPath expectDir targetName
  | ["control-admission-evidence", relPath, srcPath, targetName] =>
    controlAdmissionEvidence relPath srcPath targetName
  | ["batch", specPath] =>
    let text ← IO.FS.readFile specPath
    for line in text.splitOn "\n" do
      if line.isEmpty then continue
      match line.splitOn "\t" with
      | [route, relPath, srcPath, outDir, targetName, backend, expectedRc] =>
        let rc ← emitOne route relPath srcPath outDir targetName backend
        if toString rc != expectedRc then
          IO.eprintln s!"batch mismatch for {route} {relPath}: expected {expectedRc}, got {rc}"
          return 1
      | _ =>
        IO.eprintln s!"malformed batch spec line: {line}"
        return 2
    return 0
  | ["ops-batch", specPath, resultsPath] =>
    let text ← IO.FS.readFile specPath
    let mut results := ""
    let mut failed := false
    for line in text.splitOn "\n" do
      if line.isEmpty then continue
      match line.splitOn "\t" with
      | tag :: opArgs =>
        let rc ← match opArgs with
          | ["verify-checked", relPath, srcPath, pubDir, targetName, backend] =>
            verifyChecked relPath srcPath pubDir targetName backend
          | ["verify-unchecked", relPath, srcPath, stageDir, targetName, backend, expectedSitesSpec] =>
            verifyUnchecked relPath srcPath stageDir targetName backend expectedSitesSpec
          | ["verify-observation", route, relPath, srcPath, expectDir, targetName] =>
            verifyObservation route relPath srcPath expectDir targetName
          | ["verify-separation", relPath, srcPath, checkedDir, uncheckedDir, targetName] =>
            verifyRouteSeparation relPath srcPath checkedDir uncheckedDir targetName
          | ["site-line", relPath, srcPath, idxStr, outPath, targetName] =>
            siteLine relPath srcPath idxStr outPath targetName
          | ["emit-sigabrt", stderrPath, outDir] =>
            emitSigabrtControl stderrPath outDir
          | ["control-bir-oracle", route, relPath, srcPath, expectDir, targetName] =>
            controlBIROracle route relPath srcPath expectDir targetName
          | ["control-admission-evidence", relPath, srcPath, targetName] =>
            controlAdmissionEvidence relPath srcPath targetName
          | _ =>
            IO.eprintln s!"malformed ops-batch spec line: {line}"
            pure 2
        results := results ++ s!"{tag}\t{rc}\n"
        if rc != 0 then failed := true
      | [] =>
        IO.eprintln s!"malformed ops-batch spec line: {line}"
        failed := true
    IO.FS.writeFile resultsPath results
    return if failed then 1 else 0
  | _ =>
    IO.eprintln "usage: dual_route_emit.lean emit|emit-unchecked-after-admission|verify-checked|verify-unchecked|verify-observation|verify-separation|site-line|emit-sigabrt|control-bir-oracle|control-admission-evidence|batch|ops-batch ..."
    return 2

/-- `dispatch`, its status reported as the emitter's answer (`Concrete.CheckAnswer`); an exception
that escapes it is the emitter's own failure, which reports nothing. -/
def main (args : List String) : IO UInt32 := do
  Concrete.CheckAnswer.report (← dispatch args)
LEAN
}

# dual_route_show LABEL FILE
# Prints FILE's size and at most its first 2000 bytes on stderr, so a failing check's log
# shows what a captured stream held instead of only that the check failed.
dual_route_show() {
  local label=$1
  local file=$2
  local size
  if [ ! -f "$file" ]; then
    echo "--- $label: no file $file ---" >&2
    return 0
  fi
  size=$(wc -c <"$file" | tr -d ' ')
  echo "--- $label ($size bytes, at most 2000 shown) ---" >&2
  head -c 2000 "$file" >&2
  printf '\n--- end of %s ---\n' "$label" >&2
}

# dual_route_compile_emitter: elaborate the generated emitter once (after the library build), as
# module `DualRouteEmit` in its own directory, and point DUAL_ROUTE_EMITTER_LEAN at a file that
# only imports it, with that directory on LEAN_PATH (exported, so the mutated CLI's subprocess
# sees it). Every `lean --run "$DUAL_ROUTE_EMITTER_LEAN"` then runs the once-elaborated `main`
# instead of elaborating the emitter again.
dual_route_compile_emitter() {
  local dir="$DUAL_ROUTE_WORK/dual-route-emitter"
  mkdir -p "$dir"
  cp -- "$DUAL_ROUTE_EMITTER_LEAN" "$dir/DualRouteEmit.lean"
  echo 'import DualRouteEmit' >"$dir/Run.lean"
  (
    cd -- "$DUAL_ROUTE_ROOT"
    bounded_tool -c lake_class -l "$dir/elaborate.log" dual:emitter \
      dual_route_bounded 600 lake env lean --root="$dir" -o "$dir/DualRouteEmit.olean" "$dir/DualRouteEmit.lean"
  ) >"$dir/elaborate.log" 2>&1 || {
    cat "$dir/elaborate.log" >&2
    echo "slice0_dual_route: elaborating the emitter failed" >&2
    return 1
  }
  export LEAN_PATH="$dir${LEAN_PATH:+:$LEAN_PATH}"
  DUAL_ROUTE_EMITTER_LEAN="$dir/Run.lean"
}

# dual_route_bounded SECS CMD...
dual_route_bounded() {
  local secs=$1
  local rc=0
  shift
  bounded_run -i /dev/null "$secs" -- "${DUAL_ROUTE_CAPPED[@]}" "$@" || rc=$?
  if [ "$rc" != 0 ] && bounded_is_incomplete "$rc"; then
    echo "slice0_dual_route: INCOMPLETE (timed out twice or lost its runner): $*" >&2
  fi
  return "$rc"
}

# dual_route_emitter_run ARGS...: the once-elaborated emitter's `main` on ARGS, from the repository
# root, through bounded_tool (lib/bounded.sh) at the one site of every emitter run: its status is
# its answer when the emitter reported it (Concrete.CheckAnswer; bounded_answer_class); a status it
# did not report (Lake's or Lean's own failure, an exception that escaped it) makes the run
# INCOMPLETE.
dual_route_emitter_run() {
  (
    cd -- "$DUAL_ROUTE_ROOT"
    bounded_tool -c bounded_answer_class dual:emitter-run \
      dual_route_bounded "$DUAL_ROUTE_EMIT_SECS" lake env lean --run "$DUAL_ROUTE_EMITTER_LEAN" "$@"
  )
}

# dual_route_emit ROUTE REL_PATH SRC_PATH STAGE_DIR BACKEND
# ROUTE is checked|unchecked; BACKEND is llvm|lcb|both.
dual_route_emit() {
  local route=$1
  local rel_path=$2
  local src_path=$3
  local stage_dir=$4
  local backend=${5:-both}
  dual_route_emitter_run emit "$route" "$rel_path" "$src_path" "$stage_dir" "$DUAL_ROUTE_TARGET" "$backend"
}

# dual_route_emit_batch SPEC_FILE
# Each TSV line: ROUTE  REL_PATH  SRC_PATH  STAGE_DIR  TARGET  BACKEND  EXPECTED_RC
dual_route_emit_batch() {
  local spec_file=$1
  dual_route_emitter_run batch "$spec_file"
}

# dual_route_ops_batch SPEC_FILE RESULTS_FILE
dual_route_ops_batch() {
  local spec_file=$1
  local results_file=$2
  dual_route_emitter_run ops-batch "$spec_file" "$results_file"
}

# dual_route_verify_checked REL_PATH SRC_PATH PUB_DIR [BACKEND]
dual_route_verify_checked() {
  local rel_path=$1
  local src_path=$2
  local pub_dir=$3
  local backend=${4:-both}
  dual_route_emitter_run verify-checked "$rel_path" "$src_path" "$pub_dir" "$DUAL_ROUTE_TARGET" "$backend"
}

# dual_route_verify_unchecked REL_PATH SRC_PATH STAGE_DIR [BACKEND [EXPECTED_SITES]]
dual_route_verify_unchecked() {
  local rel_path=$1
  local src_path=$2
  local stage_dir=$3
  local backend=${4:-both}
  local expected_sites=${5:--}
  dual_route_emitter_run verify-unchecked "$rel_path" "$src_path" "$stage_dir" "$DUAL_ROUTE_TARGET" "$backend" "$expected_sites"
}

# dual_route_verify_observation ROUTE REL_PATH SRC_PATH EXPECT_DIR
dual_route_verify_observation() {
  local route=$1
  local rel_path=$2
  local src_path=$3
  local expect_dir=$4
  dual_route_emitter_run verify-observation "$route" "$rel_path" "$src_path" "$expect_dir" "$DUAL_ROUTE_TARGET"
}

# dual_route_verify_route_separation REL_PATH SRC_PATH CHECKED_DIR UNCHECKED_DIR
dual_route_verify_route_separation() {
  local rel_path=$1
  local src_path=$2
  local checked_dir=$3
  local unchecked_dir=$4
  dual_route_emitter_run verify-separation "$rel_path" "$src_path" "$checked_dir" "$unchecked_dir" "$DUAL_ROUTE_TARGET"
}

# dual_route_emit_unchecked_after_admission MODE REL_PATH SRC_PATH OUT_DIR
dual_route_emit_unchecked_after_admission() {
  local mode=$1
  local rel_path=$2
  local src_path=$3
  local out_dir=$4
  dual_route_emitter_run emit-unchecked-after-admission "$mode" "$rel_path" "$src_path" "$out_dir" "$DUAL_ROUTE_TARGET"
}

# dual_route_materialize_expect TEST_ID OUT_DIR [MANIFEST]
dual_route_materialize_expect() {
  local test_id=$1
  local out_dir=$2
  local manifest=${3:-"$DUAL_ROUTE_ROOT/tests/manifest.tsv"}
  bounded_tool -c bounded_answer_class dual:manifest-validator \
    dual_route_bounded 30 python3 -I "$DUAL_ROUTE_MANIFEST_PY" expect "$test_id" "$out_dir" "$manifest"
}

# dual_route_load_con_row TEST_ID OUT_DIR MANIFEST EXPECTED_KIND
# Materializes the expectation and resolved source from one manifest row and
# verifies the row is a con: source contained strictly inside the manifest's tests/.
dual_route_load_con_row() {
  local test_id=$1
  local out_dir=$2
  local manifest=$3
  local expected_kind=$4
  local program=""
  local expect_kind=""
  local trap_kind=""
  local trap_index=""
  local manifest_name=""
  local rel_path=""
  local source_path=""
  local project_root=""
  local tests_dir=""
  local cur=""
  local part=""
  local -a parts=()
  dual_route_materialize_expect "$test_id" "$out_dir" "$manifest" >"$out_dir.row" || return 1
  program=$(cat "$out_dir/program") || return 1
  if [[ "$program" != con:* ]]; then
    echo "slice0_dual_route: manifest row '$test_id' must be a con: source, got '$program'" >&2
    return 1
  fi
  expect_kind=$(cat "$out_dir/expect_kind") || return 1
  if [ "$expect_kind" != "$expected_kind" ]; then
    echo "slice0_dual_route: manifest row '$test_id' must have '$expected_kind' expectation, got '$expect_kind'" >&2
    return 1
  fi
  if [ "$expect_kind" = trap ]; then
    if [ ! -f "$out_dir/trap_kind" ] || [ ! -f "$out_dir/trap_index" ]; then
      echo "slice0_dual_route: manifest row '$test_id' did not materialize trap_kind and trap_index" >&2
      return 1
    fi
    trap_kind=$(cat "$out_dir/trap_kind") || return 1
    trap_index=$(cat "$out_dir/trap_index") || return 1
    if [ -z "$trap_kind" ] || ! [[ "$trap_index" =~ ^[0-9]+$ ]]; then
      echo "slice0_dual_route: manifest row '$test_id' has invalid trap metadata (kind='$trap_kind', index='$trap_index')" >&2
      return 1
    fi
  elif [ -e "$out_dir/trap_kind" ] || [ -e "$out_dir/trap_index" ]; then
    echo "slice0_dual_route: manifest row '$test_id' has unexpected trap metadata for '$expect_kind' row" >&2
    return 1
  fi
  manifest_name=$(cat "$out_dir/manifest_name") || return 1
  if [ -z "$manifest_name" ] || [ "$manifest_name" = "." ] || [ "$manifest_name" = ".." ] || [[ "$manifest_name" == */* ]]; then
    echo "slice0_dual_route: manifest row '$test_id' has invalid manifest_name '$manifest_name'" >&2
    return 1
  fi
  rel_path=$(cat "$out_dir/rel_path") || return 1
  source_path=$(cat "$out_dir/source_path") || return 1
  project_root=$(cat "$out_dir/project_root") || return 1
  tests_dir=$(cat "$out_dir/tests_dir") || return 1
  if [ -z "$rel_path" ] || [ -z "$source_path" ] || [ -z "$project_root" ] || [ -z "$tests_dir" ]; then
    echo "slice0_dual_route: manifest row '$test_id' did not resolve source metadata" >&2
    return 1
  fi
  if [ -L "$tests_dir" ] || [ ! -d "$tests_dir" ] || [ "$(basename -- "$tests_dir")" != tests ]; then
    echo "slice0_dual_route: manifest directory '$tests_dir' must be a real tests/ directory" >&2
    return 1
  fi
  if [ -L "$tests_dir/$manifest_name" ] || [ ! -f "$tests_dir/$manifest_name" ]; then
    echo "slice0_dual_route: selected manifest '$tests_dir/$manifest_name' is not a regular file" >&2
    return 1
  fi
  if [ "$source_path" != "$project_root/$rel_path" ] || [[ "$source_path" != "$tests_dir/"* ]]; then
    echo "slice0_dual_route: manifest row '$test_id' source '$source_path' is outside '$tests_dir'" >&2
    return 1
  fi
  if [ -L "$source_path" ] || [ ! -f "$source_path" ]; then
    echo "slice0_dual_route: manifest row '$test_id' source '$source_path' is not a regular file" >&2
    return 1
  fi
  IFS='/' read -r -a parts <<<"$rel_path"
  cur="$project_root"
  for part in "${parts[@]}"; do
    cur="$cur/$part"
    if [ -L "$cur" ]; then
      echo "slice0_dual_route: manifest row '$test_id' traverses symlink '$cur'" >&2
      return 1
    fi
  done
}

# dual_route_snapshot_inputs STAGE BACKEND SNAPSHOT_FILE
# Verifies every expected staged input exists as a nonempty regular non-symlink
# file and records its SHA-256 digest before native compilation.
dual_route_snapshot_inputs() {
  local stage=$1
  local backend=$2
  local snapshot=$3
  local -a inputs=()
  local name
  if [ "$backend" != lcb ]; then
    inputs+=(component.ll launcher.ll)
  fi
  if [ "$backend" != llvm ]; then
    inputs+=(lcb_body.s lcb_rt.ssa)
  fi
  for name in "${inputs[@]}"; do
    if [ -L "$stage/$name" ] || [ ! -f "$stage/$name" ] || [ ! -s "$stage/$name" ]; then
      echo "slice0_dual_route: missing or non-regular staged input: $name" >&2
      return 1
    fi
  done
  bounded_digests "$stage" "${inputs[@]}" >"$snapshot"
}

# dual_route_check_inputs STAGE SNAPSHOT_FILE
# Confirms every staged input is byte-for-byte unchanged after native compilation: the snapshot
# (dual_route_snapshot_inputs, the inputs' digests) still holds of STAGE (bounded_inventory_holds).
dual_route_check_inputs() {
  local failed
  local name
  failed=$(mktemp "$BOUNDED_DIR/inputs-failed.XXXXXX")
  if ! BOUNDED_INVENTORY_FAILED=$failed bounded_inventory_holds "$1" "$2"; then
    while read -r name; do
      echo "slice0_dual_route: staged link input changed during native build: $name" >&2
    done <"$failed"
    rm -f -- "$failed"
    return 1
  fi
  rm -f -- "$failed"
}

# dual_route_check_inventory STAGE BACKEND
# Enforces exact canonical link-inventory entry names, order, checksums, and
# runtime-premises receipt.
dual_route_check_inventory() {
  local stage=$1
  local backend=$2
  if [ ! -f "$stage/runtime-premises.txt" ] || [ -L "$stage/runtime-premises.txt" ]; then
    echo "slice0_dual_route: missing or mismatched runtime-premises.txt (missing or not a regular file)" >&2
    return 1
  fi
  if ! bounded_compare cmp -s -- "$DUAL_ROUTE_RUNTIME_PREMISES" "$stage/runtime-premises.txt"; then
    echo "slice0_dual_route: missing or mismatched runtime-premises.txt (expected, then published):" >&2
    diff -- "$DUAL_ROUTE_RUNTIME_PREMISES" "$stage/runtime-premises.txt" >&2 || true
    return 1
  fi
  if [ "$backend" != lcb ]; then
    dual_route_inventory_holds "$stage" llvm || return 1
    [ -x "$stage/llvm.exe" ] || { echo "slice0_dual_route: llvm.exe is not executable" >&2; return 1; }
  fi
  if [ "$backend" != llvm ]; then
    dual_route_inventory_holds "$stage" lcb || return 1
    [ -x "$stage/lcb.exe" ] || { echo "slice0_dual_route: lcb.exe is not executable" >&2; return 1; }
  fi
}

# dual_route_inventory_holds STAGE BACKEND: whether BACKEND.link.sha256 is byte for byte the
# SHA-256 inventory of BACKEND's published files of STAGE (llvm: component.ll launcher.ll
# component.o launcher.o llvm.exe; lcb: lcb_body.s lcb_rt.ssa lcb_body.o lcb_rt.s lcb_rt.o
# lcb.exe), in that order (bounded_inventory_holds: 0 it holds, 1 it does not; digests or a
# comparison that cannot run make the harness INCOMPLETE).
dual_route_inventory_holds() {
  case "$2" in
    llvm) bounded_inventory_holds "$1" "$1/llvm.link.sha256" component.ll launcher.ll component.o launcher.o llvm.exe ;;
    lcb) bounded_inventory_holds "$1" "$1/lcb.link.sha256" lcb_body.s lcb_rt.ssa lcb_body.o lcb_rt.s lcb_rt.o lcb.exe ;;
    *) echo "dual_route_inventory_holds: unknown backend $2" >&2; exit 2 ;;
  esac
}

# dual_route_bound_build STAGE BACKEND LOG_FILE [CANDIDATE_CLANG] and dual_route_verify_build STAGE
# BACKEND LOG_FILE: slice0_native.sh's bound build and pinned replay, through bounded_tool: the
# script's own rejection (native_class `check-failed`, exit 9) is returned; any other failure (the
# compiler, the linker, LCB) makes the run INCOMPLETE.
dual_route_bound_build() {
  local stage=$1
  local backend=$2
  local log_file=$3
  local candidate_clang=${4:-"$CONCRETE_SLICE0_CLANG"}
  local lcb_arg="-"
  local -a backend_args=()
  if [ "$backend" != llvm ]; then
    lcb_arg="$DUAL_ROUTE_LCB"
  fi
  if [ "$backend" != both ]; then
    backend_args=("$backend")
  fi
  cp -- "$DUAL_ROUTE_RUNTIME_PREMISES" "$stage/runtime-premises.txt" || return
  CONCRETE_SLICE0_CLANG="$candidate_clang" \
    bounded_tool -c native_class -l "$log_file" dual:bound-build \
    dual_route_bounded "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$DUAL_ROUTE_NATIVE" bound "$stage" "$lcb_arg" \
    ${backend_args[@]+"${backend_args[@]}"} >"$log_file" 2>&1
}

# dual_route_verify_build STAGE BACKEND LOG_FILE
dual_route_verify_build() {
  local stage=$1
  local backend=$2
  local log_file=$3
  local lcb_arg="-"
  local -a backend_args=()
  if [ "$backend" != llvm ]; then
    lcb_arg="$DUAL_ROUTE_LCB"
  fi
  if [ "$backend" != both ]; then
    backend_args=("$backend")
  fi
  bounded_tool -c native_class -l "$log_file" dual:verify-build \
    dual_route_bounded "$DUAL_ROUTE_NATIVE_SECS" \
    bash -c 'receipt=$1; shift; exec "$@" <"$receipt"' _ "$DUAL_ROUTE_RUNTIME_PREMISES" \
    bash "$DUAL_ROUTE_NATIVE" verify "$stage" "$lcb_arg" \
    ${backend_args[@]+"${backend_args[@]}"} >"$log_file" 2>&1
}

# dual_route_build_and_verify STAGE BACKEND LOG_PREFIX [CANDIDATE_CLANG]
dual_route_build_and_verify() {
  local stage=$1
  local backend=$2
  local log_prefix=$3
  local candidate_clang=${4:-"$CONCRETE_SLICE0_CLANG"}
  local snapshot="$log_prefix.inputs.sha256"
  mkdir -p "$(dirname -- "$log_prefix")"
  dual_route_snapshot_inputs "$stage" "$backend" "$snapshot" 2>"$log_prefix.snapshot.log" || {
    cat "$log_prefix.snapshot.log" >&2
    return 1
  }
  dual_route_bound_build "$stage" "$backend" "$log_prefix.bound.log" "$candidate_clang" || {
    cat "$log_prefix.bound.log" >&2
    return 1
  }
  dual_route_check_inputs "$stage" "$snapshot" 2>"$log_prefix.inputs.log" || {
    cat "$log_prefix.inputs.log" >&2
    return 1
  }
  dual_route_check_inventory "$stage" "$backend" 2>"$log_prefix.inventory.log" || {
    cat "$log_prefix.inventory.log" >&2
    return 1
  }
  dual_route_verify_build "$stage" "$backend" "$log_prefix.verify.log" || {
    cat "$log_prefix.verify.log" >&2
    return 1
  }
}

# dual_route_observe EXE OUT_PREFIX [SECS [RETRY [MEM_MB]]]
# Runs EXE under bounded_run through the POSIX waitpid observer so normal exit
# status and terminating signal are recorded separately (.reason, .status, .signal).
dual_route_observe() {
  local exe=$1
  local out_prefix=$2
  local secs=${3:-"$DUAL_ROUTE_RUN_SECS"}
  local retry=${4:-"$DUAL_ROUTE_RUN_RETRY"}
  local mem_mb=${5:-1024}
  local meta="$out_prefix.observe.meta"
  local rc=0
  local obs_reason=""
  local obs_status=""
  local obs_signal=""
  local extra=""
  rm -f -- "$meta" "$out_prefix.reason" "$out_prefix.status" "$out_prefix.signal" \
    "$out_prefix.stdout" "$out_prefix.stderr"
  # The observer is a tool (bounded_tool, dual_route_observer_class): its own failure, and an
  # executable it could not start, make the harness INCOMPLETE; only a run that did not finish is
  # the observation's (`incomplete`, recorded below); anything else is the record it wrote.
  bounded_tool -c dual_route_observer_class -l "$meta" dual:observe \
    bounded_run -i /dev/null -r "$retry" "$secs" -- \
    "${DUAL_ROUTE_CAPPED[@]}" python3 -I "$DUAL_ROUTE_OBSERVER_PY" \
    --meta "$meta" --mem-mb "$mem_mb" -- "$exe" \
    >"$out_prefix.stdout" 2>"$out_prefix.stderr" || rc=$?
  if bounded_is_incomplete "$rc"; then
    # `incomplete` (a timeout) is an observation a control may expect; `runner-failed`,
    # `launch-failed` and `interrupted` (the observer itself ended from outside) are not, and
    # bounded_run has logged them, so the harness is INCOMPLETE. `capture-failed` (the streams
    # were not delivered whole, which bounded_run has logged too) is no observation at all: none
    # of its files is left for the judge, which is then INCOMPLETE (bounded_observed).
    rm -f -- "$meta"
    obs_reason=$(bounded_outcome)
    if [ "$obs_reason" = capture-failed ]; then
      rm -f -- "$out_prefix.stdout" "$out_prefix.stderr"
      return 0
    fi
    obs_status=none
    obs_signal=none
  else
    # The class was `ok`: the observer wrote one valid record (dual_route_observer_meta).
    IFS=$'\t' read -r obs_reason obs_status obs_signal extra <"$meta"
    rm -f -- "$meta"
  fi
  # A record that cannot be written is logged and left absent (bounded_put): INCOMPLETE as above.
  bounded_put "$out_prefix.reason" "$obs_reason" && bounded_put "$out_prefix.status" "$obs_status" &&
    bounded_put "$out_prefix.signal" "$obs_signal" || true
}

_dual_route_valid_term() {
  local reason=$1
  local status=$2
  local sig=$3
  case "$reason" in
    exit)
      [[ "$status" =~ ^[0-9]+$ ]] && [ "$status" -le 255 ] && [ "$sig" = none ]
      ;;
    signal)
      # A terminating signal is 7 bits of a wait status, 0x7f marking a stopped process: 1 to 126.
      [ "$status" = none ] && [[ "$sig" =~ ^[1-9][0-9]*$ ]] && [ "$sig" -le 126 ]
      ;;
    incomplete)
      [ "$status" = none ] && [ "$sig" = none ]
      ;;
    *)
      return 1
      ;;
  esac
}

# dual_route_observer_meta META: META is a regular file holding one valid termination record of a
# run that finished (`exit STATUS none` or `signal none SIGNAL`, tab-separated).
dual_route_observer_meta() {
  local reason status sig extra
  [ -f "$1" ] && [ ! -L "$1" ] && IFS=$'\t' read -r reason status sig extra <"$1" && [ -z "$extra" ] &&
    _dual_route_valid_term "$reason" "$status" "$sig" && [ "$reason" != incomplete ]
}

# dual_route_observer_class RC META: the class of an observer run for bounded_tool: `ok` when it
# exited 0 and wrote a valid META (dual_route_observer_meta), the record of a run of the
# executable under test, which the observer itself started and waited for; `exit 124` when the
# bounded run did not finish (a timeout, a lost watchdog, or an observer whose own end was not its
# own, which bounded_run has logged and the caller records as `incomplete`, `runner-failed` or
# `interrupted`); `tool-failure` otherwise: the observer failed (a usage error, an unexpected wait
# status, a crash, a missing python3), could not start the executable (its `exec failed`, exit 4:
# a missing or unexecutable file, or a limit it could not set), so nothing ran, or saw an end
# that is not the executable's own (exit 3: a signal from outside, or exit 126 or 127 through a
# loader or interpreter).
dual_route_observer_class() {
  if [ "$1" = 0 ] && dual_route_observer_meta "$2"; then echo ok
  elif bounded_is_incomplete "$1"; then echo "exit 124"
  else echo tool-failure; fi
}

# _dual_route_whole_term FILES REASON STATUS SIGNAL: the termination the records FILES name hold is one dual_route_observe writes: an end the observer saw (_dual_route_valid_term), or
# a run bounded_run did not finish (`runner-failed`, `launch-failed`, `interrupted`, which it has
# logged; with no status and no signal). Any other tuple (an exit with a signal, a status above
# 255, a signal with a status, a signal above 126) is no observation: logged as malformed and
# exit 3, never a pass or a difference.
_dual_route_whole_term() {
  case "$2" in
    runner-failed|launch-failed|interrupted) [ "$3" = none ] && [ "$4" = none ] && return 0 ;;
    *) _dual_route_valid_term "$2" "$3" "$4" && return 0 ;;
  esac
  printf 'tool-failed observation malformed: %s (%s %s %s)\n' \
    "$1" "$2" "$3" "$4" >>"$BOUNDED_GATE_LOG"
  echo "INCOMPLETE: $1 records no possible end ($2, status $3, signal $4): not a pass and not a failed check" >&2
  exit 3
}

# dual_route_judge EXPECTED_DIR OBS_PREFIX
# Requires a valid termination reason (exit, signal, or explicit incomplete;
# never runner-failed), consistent separate status and signal fields,
# byte-identical reason/status/signal/stderr, and strictly empty stdout.
# Every file it reads must be there, and each reason, status and signal must be one record of the
# form dual_route_observe writes (bounded_observed, bounded_record), and together a termination it
# writes (_dual_route_whole_term): a missing, unreadable or malformed one, or an impossible
# termination, is INCOMPLETE (exit 3), never a pass or a difference.
dual_route_judge() {
  local expected_dir=$1
  local obs_prefix=$2
  local reasons='exit|signal|incomplete|runner-failed|launch-failed|interrupted'
  local exp_reason=""
  local exp_status=""
  local exp_signal=""
  local obs_reason=""
  local obs_status=""
  local obs_signal=""
  bounded_observed "$expected_dir/stderr" "$obs_prefix.stderr" "$obs_prefix.stdout"
  bounded_record exp_reason "$expected_dir/reason" "$reasons"
  bounded_record exp_status "$expected_dir/status" "none|$bounded_status_ere"
  bounded_record exp_signal "$expected_dir/signal" 'none|[0-9]{1,3}'
  bounded_record obs_reason "$obs_prefix.reason" "$reasons"
  bounded_record obs_status "$obs_prefix.status" "none|$bounded_status_ere"
  bounded_record obs_signal "$obs_prefix.signal" 'none|[0-9]{1,3}'
  _dual_route_whole_term "$expected_dir/{reason,status,signal}" "$exp_reason" "$exp_status" "$exp_signal"
  _dual_route_whole_term "$obs_prefix.{reason,status,signal}" "$obs_reason" "$obs_status" "$obs_signal"
  _dual_route_valid_term "$exp_reason" "$exp_status" "$exp_signal" &&
    _dual_route_valid_term "$obs_reason" "$obs_status" "$obs_signal" &&
    bounded_compare cmp -s "$expected_dir/reason" "$obs_prefix.reason" &&
    bounded_compare cmp -s "$expected_dir/status" "$obs_prefix.status" &&
    bounded_compare cmp -s "$expected_dir/signal" "$obs_prefix.signal" &&
    bounded_compare cmp -s "$expected_dir/stderr" "$obs_prefix.stderr" &&
    [ ! -s "$obs_prefix.stdout" ]
}

# dual_route_make_clang_wrapper WRAPPER_PATH MODE MARKER_FILE [REPLACEMENT_DIR]
# Creates a standalone candidate clang wrapper (safe under slice0_native.sh's
# `env -i`) that injects one specific link-order, object-substitution, or
# input-mutation fault and records activation in MARKER_FILE outside the stage.
dual_route_make_clang_wrapper() {
  local wrapper_path=$1
  local mode=$2
  local marker_file=$3
  local replacement_dir=${4:-""}
  {
    printf '#!/usr/bin/env bash\n'
    printf 'set -euo pipefail\n'
    printf 'MODE=%q\n' "$mode"
    printf 'MARKER=%q\n' "$marker_file"
    printf 'REPLACEMENT=%q\n' "$replacement_dir"
    printf 'REAL_CLANG=%q\n' "$CONCRETE_SLICE0_CLANG"
    cat <<'BODY'
has_arg() {
  local needle=$1
  local arg
  shift
  for arg in "$@"; do
    if [ "$arg" = "$needle" ]; then return 0; fi
  done
  return 1
}

declare -a rewritten=()
case "$MODE" in
  reverse-llvm-link-order)
    if has_arg llvm.exe "$@" && has_arg component.o "$@" && has_arg launcher.o "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      for arg in "$@"; do
        case "$arg" in
          component.o) rewritten+=(launcher.o) ;;
          launcher.o) rewritten+=(component.o) ;;
          *) rewritten+=("$arg") ;;
        esac
      done
      exec "$REAL_CLANG" "${rewritten[@]}"
    fi
    ;;
  reverse-lcb-link-order)
    if has_arg lcb.exe "$@" && has_arg lcb_body.o "$@" && has_arg lcb_rt.o "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      for arg in "$@"; do
        case "$arg" in
          lcb_body.o) rewritten+=(lcb_rt.o) ;;
          lcb_rt.o) rewritten+=(lcb_body.o) ;;
          *) rewritten+=("$arg") ;;
        esac
      done
      exec "$REAL_CLANG" "${rewritten[@]}"
    fi
    ;;
  link-substitute-llvm-component)
    if has_arg llvm.exe "$@" && has_arg component.o "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      for arg in "$@"; do
        if [ "$arg" = component.o ]; then rewritten+=("$REPLACEMENT/component.o")
        else rewritten+=("$arg"); fi
      done
      exec "$REAL_CLANG" "${rewritten[@]}"
    fi
    ;;
  link-substitute-llvm-launcher)
    if has_arg llvm.exe "$@" && has_arg launcher.o "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      for arg in "$@"; do
        if [ "$arg" = launcher.o ]; then rewritten+=("$REPLACEMENT/launcher.o")
        else rewritten+=("$arg"); fi
      done
      exec "$REAL_CLANG" "${rewritten[@]}"
    fi
    ;;
  link-substitute-lcb-body)
    if has_arg lcb.exe "$@" && has_arg lcb_body.o "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      for arg in "$@"; do
        if [ "$arg" = lcb_body.o ]; then rewritten+=("$REPLACEMENT/lcb_body.o")
        else rewritten+=("$arg"); fi
      done
      exec "$REAL_CLANG" "${rewritten[@]}"
    fi
    ;;
  link-substitute-lcb-rt)
    if has_arg lcb.exe "$@" && has_arg lcb_rt.o "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      for arg in "$@"; do
        if [ "$arg" = lcb_rt.o ]; then rewritten+=("$REPLACEMENT/lcb_rt.o")
        else rewritten+=("$arg"); fi
      done
      exec "$REAL_CLANG" "${rewritten[@]}"
    fi
    ;;
  overwrite-llvm-component-obj)
    if has_arg launcher.ll "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      cp -- "$REPLACEMENT/component.o" component.o
    fi
    ;;
  overwrite-lcb-body-obj)
    if has_arg lcb_rt.s "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      cp -- "$REPLACEMENT/lcb_body.o" lcb_body.o
    fi
    ;;
  mutate-llvm-launcher-ll)
    if has_arg llvm.exe "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      printf '\n; mutated\n' >>launcher.ll
    fi
    ;;
  mutate-lcb-body-s)
    if has_arg lcb.exe "$@"; then
      printf '%s\n' "$MODE" >"$MARKER"
      printf '\n' >>lcb_body.s
    fi
    ;;
  *)
    echo "dual_route_make_clang_wrapper: unknown mode $MODE" >&2
    exit 2
    ;;
esac
exec "$REAL_CLANG" "$@"
BODY
  } >"$wrapper_path"
  chmod +x "$wrapper_path"
}
