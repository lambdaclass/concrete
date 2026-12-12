import Concrete.Driver.Project
import Concrete.Driver.Registry

/-!
# The bytes one slice-0 `concrete build` reads, and the run on them

`concrete build SOURCE.con` reads three byte sequences (`BuildBytes`): the bytes of the `SOURCE`
argument, the bytes of the root manifest `Concrete.toml` (or its absence) and the bytes of the
source file. Slice 0 builds one source file: its project inventory is that one path with that
file's bytes, loaded as a single-file project table (`Stages.Input.ofPath`).

**One loading path.** `BuildBytes.loadVia` is the CLI's loading over any monad of reads, in the
CLI's order: admission of the argument's exact bytes (`admitArgument`: `SourcePath.parse`, whose
rules include that every byte is ASCII, so ill-formed UTF-8 is refused (`SourcePath.parse_iff`),
then the `.con` rule `conFile`), the canonical-path check, the manifest's read and resolution
(`Project.resolve`: the byte envelope, UTF-8 decoding, the bounded TOML syntax, the pin gate, the
schema and the identity), then the source file's read, loaded as the project's only file.
`selectBuild` runs `loadVia` in `IO` with the CLI's reads (`IO.FS.realPath` and the canonical
check, `Project.readManifest`, `IO.FS.readBinFile`); it has no other loading code.
`BuildBytes.load` is the loading of bytes already read, and `BuildBytes.loadVia_reads` proves, in
every lawful monad, that `loadVia` gives `load` of the argument's bytes and the bytes the two reads
return. `BuildBytes.run` runs the registered chain of `backend` on `route` from those bytes, at the
production profile whose SSA work limit the manifest selects (`ssaWorkOf`); on the checked route it
is `Driver.build` (`run_checked`), which `selectBuild`'s claim selection runs (`cliClaims_build`).
Source-file UTF-8 decoding is the lexer's (`Concrete.Lex.decodeUtf8_sound`,
`Concrete.Lex.decodeUtf8_complete`).

**Assumptions outside Lean.** Applying `loadVia_reads` to a run of the installed executable assumes
(1) that the runtime passes the `SOURCE` argument as the `String` whose UTF-8 encoding is the
argument's bytes, so `BuildBytes.path` is `source.toString.toUTF8` (an argument that is not valid
UTF-8 reaches Lean altered, and admission refuses every non-ASCII byte either way); (2) that the
canonical check, `Project.readManifest` and `IO.FS.readBinFile` return `pure` of the place and the
files' current bytes (the `locate`, `readManifest` and `readSource` hypotheses), with no change to
the files between the reads. The catalog's `P_lean_runtime` names these reads.
-/

namespace Concrete.Driver

open ConcreteSpec.Core (SourcePath SourceText)
open ConcreteSpec.Core.SourcePathSpan (Project)
open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The exact bytes one slice-0 `concrete build` reads: the `SOURCE` argument, the root manifest
(`none` when `Concrete.toml` is absent, single-file mode) and the source file. -/
structure BuildBytes where
  path : ByteArray
  manifest : Option ByteArray
  source : ByteArray

/-- What loading the bytes gives: the manifest's resolution and the loaded input. -/
structure Loaded where
  resolution : Project.Resolution
  input : Stages.Input

/-- The single-file project the bytes denote once `path` is admitted. -/
def BuildBytes.project (bytes : BuildBytes) (path : SourcePath) : Project :=
  .singleton path (.ofBytes bytes.source.data.toList)

/-- The slice-0 stage source the bytes denote once `path` is admitted: the project's only file. -/
def BuildBytes.stageSource (bytes : BuildBytes) (path : SourcePath) : Source :=
  ⟨bytes.project path, ⟨0⟩, slice0⟩

/-- The `.con` rule `concrete build` applies to its admitted argument: the last component is a
nonempty stem followed by `.con`. Over the ASCII paths admission leaves this is the host's
`System.FilePath.extension = some "con"`, stated on the admitted bytes so the kernel evaluates it. -/
def conFile (path : SourcePath) : Bool :=
  let name := (path.raw.bytes.reverse.takeWhile (· != 47)).reverse
  4 < name.length && name.drop (name.length - 4) == [46, 99, 111, 110]

/-- The refusal of an admitted argument that does not name a `.con` file. -/
def notConFile : Refusal := .usageError "expected a project-relative .con path"

/-- Admission of the `SOURCE` argument's exact bytes: path admission, then the `.con` rule. -/
def admitArgument (argument : ByteArray) : Except Refusal SourcePath := do
  let path ← (SourcePath.parse (.ofBytes argument.data.toList)).mapError Refusal.path
  unless conFile path do throw notConFile
  return path

/-- The CLI's loading, in its order, over any monad of reads: admission of the argument's bytes,
`locate` (the CLI's canonical-path check, which only refuses or gives the place to read from),
the manifest's read and resolution, then the source file's read, loaded as the project's only
file. `selectBuild` runs it in `IO` with the CLI's reads; `BuildBytes.load` runs it on bytes
already read. The two share this one definition. -/
def BuildBytes.loadVia {m : Type → Type} [Monad m] {ρ : Type} (argument : ByteArray)
    (locate : ExceptT Refusal m ρ) (readManifest : ρ → ExceptT Refusal m (Option ByteArray))
    (readSource : ρ → ExceptT Refusal m ByteArray) : ExceptT Refusal m Loaded := do
  let path ← ExceptT.mk (pure (admitArgument argument))
  let place ← locate
  let manifest ← readManifest place
  let resolution ← ExceptT.mk (pure ((Project.resolve manifest).mapError Refusal.manifest))
  let source ← readSource place
  let input ← ExceptT.mk (pure (Stages.Input.ofPath path source))
  return ⟨resolution, input⟩

/-- The CLI's loading of bytes already read: admission of the argument's bytes, the manifest's
resolution, then the file's bytes as the project's only file. `loadVia_reads` shows it is the
CLI's loading (`loadVia`) whenever the reads return these bytes. -/
def BuildBytes.load (bytes : BuildBytes) : Except Refusal Loaded :=
  match admitArgument bytes.path with
  | .error e => .error e
  | .ok path =>
    match (Project.resolve bytes.manifest).mapError Refusal.manifest with
    | .error e => .error e
    | .ok resolution =>
      match Stages.Input.ofPath path bytes.source with
      | .error e => .error e
      | .ok input => .ok ⟨resolution, input⟩

/-- The run of the registered chain of `backend` on `route` from the bytes, at the production
profile on `target` whose SSA work limit the manifest selects, with the CLI's refusals. -/
def BuildBytes.run (backend : BackendKind) (route : Route) (target : Backend.LCB.Target)
    (bytes : BuildBytes) :
    Except Refusal
      (Σ resolution : Project.Resolution,
        BackendOutput (productionProfile backend target (ssaWorkOf resolution.settings))) := do
  let loaded ← bytes.load
  let output ← (Driver.run (production (productionProfile backend target
    (ssaWorkOf loaded.resolution.settings))) route loaded.input.stageSource).mapError
      (Failure.toRefusal backend)
  return ⟨loaded.resolution, output⟩

/-- On the checked route, the run on the bytes is the CLI's `Driver.build` on what `load` gives. -/
theorem BuildBytes.run_checked (backend : BackendKind) (target : Backend.LCB.Target) (bytes : BuildBytes) :
    bytes.run backend .checked target = bytes.load.bind fun loaded =>
      (build backend target (ssaWorkOf loaded.resolution.settings) loaded.input.stageSource).map
        fun output => ⟨loaded.resolution, output⟩ := by
  unfold BuildBytes.run
  cases bytes.load with
  | error _ => rfl
  | ok loaded =>
    change ((Driver.run _ _ _).mapError _).bind _ = (build _ _ _ _).map _
    rw [build_eq_run]
    cases Driver.run (production (productionProfile backend target
      (ssaWorkOf loaded.resolution.settings))) .checked loaded.input.stageSource <;> rfl

/-- **The CLI's loading is `load` of the bytes its reads return.** In every lawful monad (`IO`
included), when `locate` gives `place` and the two reads at `place` return `manifest` and
`source`, the CLI's loading (`loadVia`, which `selectBuild` runs) gives exactly `load` of the
argument's bytes, `manifest` and `source`; when admission refuses, it refuses without reading. -/
theorem BuildBytes.loadVia_reads {m : Type → Type} [Monad m] [LawfulMonad m] {ρ : Type}
    (argument : ByteArray) {locate : ExceptT Refusal m ρ}
    {readManifest : ρ → ExceptT Refusal m (Option ByteArray)}
    {readSource : ρ → ExceptT Refusal m ByteArray} {place : ρ} {manifest : Option ByteArray}
    {source : ByteArray} (located : locate = pure place) (manifestRead : readManifest place = pure manifest)
    (sourceRead : readSource place = pure source) :
    (BuildBytes.loadVia argument locate readManifest readSource).run =
      pure (BuildBytes.load ⟨argument, manifest, source⟩) := by
  subst located
  unfold BuildBytes.loadVia BuildBytes.load
  cases admitted : admitArgument argument with
  | error _ => simp [ExceptT.run_bind, ExceptT.run_mk]
  | ok path =>
    cases resolved : (Project.resolve manifest).mapError Refusal.manifest with
    | error _ => simp [resolved, manifestRead, ExceptT.run_bind, ExceptT.run_mk]
    | ok resolution =>
      cases input : Stages.Input.ofPath path source <;>
        simp [resolved, input, manifestRead, sourceRead, ExceptT.run_bind, ExceptT.run_mk,
          ExceptT.run_map, Except.map]

/-- Admission of the argument's bytes is path admission and the `.con` rule. -/
theorem admitArgument_ok {argument : ByteArray} {path : SourcePath}
    (ok : admitArgument argument = .ok path) :
    SourcePath.parse (.ofBytes argument.data.toList) = .ok path ∧ conFile path = true := by
  unfold admitArgument at ok
  cases parsed : SourcePath.parse (.ofBytes argument.data.toList) with
  | error _ => simp [parsed, Except.mapError, bind, Except.bind] at ok
  | ok p =>
    simp only [parsed, Except.mapError, bind, Except.bind] at ok
    cases con : conFile p
    · simp [con, throw, throwThe, MonadExceptOf.throw] at ok
    · simp [con, pure, Except.pure] at ok; exact ⟨ok ▸ rfl, ok ▸ con⟩

/-- A successful load admitted the argument's bytes as a path naming a `.con` file, resolved the
manifest's bytes, and loaded the file's bytes as the only file of the project that path and those
bytes denote. -/
theorem BuildBytes.load_ok {bytes : BuildBytes} {loaded : Loaded} (ok : bytes.load = .ok loaded) :
    ∃ path, SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧ conFile path = true ∧
      Project.resolve bytes.manifest = .ok loaded.resolution ∧
      loaded.input.stageSource = bytes.stageSource path := by
  unfold BuildBytes.load at ok
  cases admitted : admitArgument bytes.path with
  | error _ => rw [admitted] at ok; cases ok
  | ok path =>
    obtain ⟨parsed, con⟩ := admitArgument_ok admitted
    rw [admitted] at ok
    cases resolved : (Project.resolve bytes.manifest).mapError Refusal.manifest with
    | error _ => rw [resolved] at ok; cases ok
    | ok resolution =>
      rw [resolved] at ok
      dsimp only at ok
      cases input : Stages.Input.ofPath path bytes.source with
      | error _ => rw [input] at ok; cases ok
      | ok i =>
        rw [input] at ok
        cases ok
        refine ⟨path, parsed, con, ?_, ?_⟩
        · cases r : Project.resolve bytes.manifest <;> rw [r] at resolved <;> cases resolved; rfl
        · unfold Stages.Input.ofPath Stages.Input.resolve at input
          split at input
          · cases input
          · cases input; rfl

/-- A successful run on the bytes loaded them (`BuildBytes.load_ok`) and ran the registered chain on
the stage source they denote, at the profile the resolved manifest selects. -/
theorem BuildBytes.run_ok {backend : BackendKind} {route : Route} {target : Backend.LCB.Target}
    {bytes : BuildBytes} {resolution : Project.Resolution}
    {output : BackendOutput (productionProfile backend target (ssaWorkOf resolution.settings))}
    (ran : bytes.run backend route target = .ok ⟨resolution, output⟩) :
    ∃ path, SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧ conFile path = true ∧
      Project.resolve bytes.manifest = .ok resolution ∧
      Driver.run (production (productionProfile backend target (ssaWorkOf resolution.settings)))
        route (bytes.stageSource path) = .ok output := by
  unfold BuildBytes.run at ran
  cases loaded : bytes.load with
  | error _ => rw [loaded] at ran; cases ran
  | ok l =>
    rw [loaded] at ran
    obtain ⟨path, parsed, con, resolved, source⟩ := BuildBytes.load_ok loaded
    change ((Driver.run _ route l.input.stageSource).mapError _).bind _ = _ at ran
    cases r : Driver.run (production (productionProfile backend target
      (ssaWorkOf l.resolution.settings))) route l.input.stageSource with
    | error _ => rw [r] at ran; cases ran
    | ok o =>
      rw [r] at ran
      cases ran
      exact ⟨path, parsed, con, resolved, source ▸ r⟩

/-- Conversely, a load and a registered run on the loaded input give the run on the bytes. Kernel
controls use it to evaluate the load and the run apart. -/
theorem BuildBytes.run_of_load {backend : BackendKind} {route : Route} {target : Backend.LCB.Target}
    {bytes : BuildBytes} {loaded : Loaded}
    {output : BackendOutput (productionProfile backend target (ssaWorkOf loaded.resolution.settings))}
    (load : bytes.load = .ok loaded)
    (ran : Driver.run (production (productionProfile backend target
      (ssaWorkOf loaded.resolution.settings))) route loaded.input.stageSource = .ok output) :
    bytes.run backend route target = .ok ⟨loaded.resolution, output⟩ := by
  unfold BuildBytes.run
  rw [load]
  change ((Driver.run _ route loaded.input.stageSource).mapError _).bind _ = _
  rw [ran]
  rfl

end Concrete.Driver
