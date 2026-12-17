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
`selectBuild` runs `loadVia` in `IO` with the CLI's reads (`BuildBytes.cliLocate`: `IO.FS.realPath`
and the canonical check; `BuildBytes.cliReadManifest`: `Project.readManifest`;
`BuildBytes.cliReadSource`: `IO.FS.readBinFile`); it has no other loading code.
`BuildBytes.load` is the loading of bytes already read. `BuildBytes.loadVia_reads` proves in `IO`,
over the worlds the reads run in, that when the reads return a place, a manifest and a source,
`loadVia` returns `load` of the argument's bytes and those bytes; `BuildBytes.loadCli_reads` is that
theorem at the CLI's own reads. `BuildBytes.run` runs the registered chain of `backend` on `route`
from those bytes, at the production profile whose SSA work limit (`ssaWorkOf`) and image
stack budget (`imageStackBytesOf`) the manifest selects; on the checked route it is `Driver.build` (`run_checked`), which `selectBuild`'s
claim selection runs (`cliClaims_build`). `selectBuild` also refuses, outside `BuildBytes.run`, a
source past the token or nesting limit (`sourceLimitRefusal`, before the source phase) and, on a
target without a final-image checker, a manifest that sets `[policy] max-stack-bytes`
(`targetStackRefusal`, after both phases); the publication refuses a linked image above that limit
or without a bound (`Native.admitStack`). Those refusals are not part of `run`, so a `run` that
succeeds can still be refused by the CLI.
Source-file UTF-8 decoding is the lexer's (`Concrete.Lex.decodeUtf8_sound`,
`Concrete.Lex.decodeUtf8_complete`).

**Assumptions outside Lean.** Applying `loadCli_reads` to a run of the installed executable assumes
(1) that the runtime passes the `SOURCE` argument as the `String` whose UTF-8 encoding is the
argument's bytes, so `BuildBytes.path` is `source.toString.toUTF8` (an argument that is not valid
UTF-8 reaches Lean altered, and admission refuses every non-ASCII byte either way); (2) that the
runtime runs the CLI's three reads as their `IO` definitions state: the canonical check succeeds
with the place of the file, `Project.readManifest` returns the bytes of `Concrete.toml` or its
absence, and `IO.FS.readBinFile` returns the source file's bytes, each as the file is when it is
read, with no change to the files between the reads (the theorem's hypotheses are exactly what each
read returned). The catalog's `P_lean_runtime` names these reads.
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

/-- What loading the bytes gives: the manifest's bytes as read (`none` when absent), their
resolution (`resolved`: it is `Project.resolve` of those bytes, so a `Loaded` cannot pair one
project's bytes with another's identity, version or settings) and the loaded input. -/
structure Loaded where
  manifest : Option ByteArray
  resolution : Project.Resolution
  resolved : Project.resolve manifest = .ok resolution
  input : Stages.Input

/-- The recorded identity of a loaded project is the identity of the manifest bytes it holds. -/
theorem Loaded.identity (loaded : Loaded) :
    Project.ManifestIdentity.of? loaded.manifest = some loaded.resolution.identity :=
  Project.resolve_identity loaded.resolved

/-- A result's value with the proof that the result is it. -/
def withProof {ε α : Type} : (result : Except ε α) → Except ε {value // result = .ok value}
  | .ok value => .ok ⟨value, rfl⟩
  | .error e => .error e

/-- The resolution of a manifest's bytes with its proof, or the CLI's refusal of them. -/
def resolveManifest (manifest : Option ByteArray) :
    Except Refusal {resolution // Project.resolve manifest = .ok resolution} :=
  (withProof (Project.resolve manifest)).mapError Refusal.manifest

/-- A manifest refusal of the CLI is the refusal of its bytes' resolution. -/
theorem resolveManifest_error {manifest : Option ByteArray} {refusal : Refusal}
    (refused : resolveManifest manifest = .error refusal) :
    ∃ e, Project.resolve manifest = .error e ∧ refusal = .manifest e := by
  unfold resolveManifest at refused
  generalize Project.resolve manifest = result at refused ⊢
  cases result <;> cases refused
  exact ⟨_, rfl, rfl⟩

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
  let ⟨resolution, resolved⟩ ← ExceptT.mk (pure (resolveManifest manifest))
  let source ← readSource place
  let input ← ExceptT.mk (pure (Stages.Input.ofPath path source))
  return ⟨manifest, resolution, resolved, input⟩

/-- The CLI's loading of bytes already read: admission of the argument's bytes, the manifest's
resolution, then the file's bytes as the project's only file. `loadVia_reads` shows it is the
CLI's loading (`loadVia`) whenever the reads return these bytes. -/
def BuildBytes.load (bytes : BuildBytes) : Except Refusal Loaded :=
  match admitArgument bytes.path with
  | .error e => .error e
  | .ok path =>
    match resolveManifest bytes.manifest with
    | .error e => .error e
    | .ok ⟨resolution, resolved⟩ =>
      match Stages.Input.ofPath path bytes.source with
      | .error e => .error e
      | .ok input => .ok ⟨bytes.manifest, resolution, resolved, input⟩

/-- The run of the registered chain of `backend` on `route` from the bytes, at the production
profile on `target` whose SSA work limit and image stack budget the manifest selects, with the CLI's refusals. -/
def BuildBytes.run (backend : BackendKind) (route : Route) (target : Backend.LCB.Target)
    (bytes : BuildBytes) :
    Except Refusal
      (Σ resolution : Project.Resolution,
        BackendOutput (productionProfile backend target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings))) := do
  let loaded ← bytes.load
  let output ← (Driver.run (production (productionProfile backend target
    (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))) route loaded.input.stageSource).mapError
      (Failure.toRefusal backend)
  return ⟨loaded.resolution, output⟩

/-- On the checked route, the run on the bytes is the CLI's `Driver.build` on what `load` gives. -/
theorem BuildBytes.run_checked (backend : BackendKind) (target : Backend.LCB.Target) (bytes : BuildBytes) :
    bytes.run backend .checked target = bytes.load.bind fun loaded =>
      (build backend target (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings)
        loaded.input.stageSource).map
        fun output => ⟨loaded.resolution, output⟩ := by
  unfold BuildBytes.run
  cases bytes.load with
  | error _ => rfl
  | ok loaded =>
    change ((Driver.run _ _ _).mapError _).bind _ = (build _ _ _ _ _).map _
    rw [build_eq_run]
    cases Driver.run (production (productionProfile backend target
      (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))) .checked loaded.input.stageSource <;> rfl

private theorem io_bind_ok {ε α β : Type} {x : ExceptT ε IO α} {f : α → ExceptT ε IO β}
    {w w' : Void IO.RealWorld} {a : α} (h : x.run w = .ok (.ok a) w') :
    (x >>= f).run w = (f a).run w' := by
  show EST.bind x.run _ w = _
  simp only [EST.bind, h, ExceptT.bindCont]
  rfl

private theorem io_bind_error {ε α β : Type} {x : ExceptT ε IO α} {f : α → ExceptT ε IO β}
    {w w' : Void IO.RealWorld} {e : ε} (h : x.run w = .ok (.error e) w') :
    (x >>= f).run w = .ok (.error e) w' := by
  show EST.bind x.run _ w = _
  simp only [EST.bind, h, ExceptT.bindCont]
  rfl

private theorem io_mk_pure {ε α : Type} (r : Except ε α) (w : Void IO.RealWorld) :
    (ExceptT.mk (pure r) : ExceptT ε IO α).run w = .ok r w := rfl

/-- **The CLI's loading is `load` of the bytes its reads return**, in `IO`. An `IO` action is a
function of the world (`EST`, over `Void IO.RealWorld`); the hypotheses are what the three reads
returned when run in turn from the world `w₀`: `locate` gave `place` and left `w₁`, the manifest
read at `place` from `w₁` gave `manifest` and left `w₂`, the source read from `w₂` gave `source`.
Then `loadVia` from `w₀` succeeds with exactly `load` of the argument's bytes, `manifest` and
`source`, in some world. The statement takes all three reads' results as hypotheses; it does not
state which reads `loadVia` makes (by its definition, none when admission refuses and no source
read when the manifest is refused). `BuildBytes.loadCli_reads` (below, in this module) is this
theorem at the CLI's own reads. -/
theorem BuildBytes.loadVia_reads {ρ : Type} (argument : ByteArray)
    {locate : ExceptT Refusal IO ρ}
    {readManifest : ρ → ExceptT Refusal IO (Option ByteArray)}
    {readSource : ρ → ExceptT Refusal IO ByteArray}
    {w₀ w₁ w₂ w₃ : Void IO.RealWorld} {place : ρ} {manifest : Option ByteArray} {source : ByteArray}
    (located : locate.run w₀ = .ok (.ok place) w₁)
    (manifestRead : (readManifest place).run w₁ = .ok (.ok manifest) w₂)
    (sourceRead : (readSource place).run w₂ = .ok (.ok source) w₃) :
    ∃ w, (BuildBytes.loadVia argument locate readManifest readSource).run w₀ =
      .ok (BuildBytes.load ⟨argument, manifest, source⟩) w := by
  unfold BuildBytes.loadVia BuildBytes.load
  dsimp only
  cases admitArgument argument with
  | error e => exact ⟨w₀, io_bind_error (io_mk_pure _ _)⟩
  | ok path =>
    rw [io_bind_ok (io_mk_pure _ _), io_bind_ok located, io_bind_ok manifestRead]
    cases resolveManifest manifest with
    | error e => exact ⟨w₂, io_bind_error (io_mk_pure _ _)⟩
    | ok resolution =>
      rw [io_bind_ok (io_mk_pure _ _), io_bind_ok sourceRead]
      cases input : Stages.Input.ofPath path source with
      | error e => exact ⟨w₃, by rw [io_bind_error (io_mk_pure _ _)]; simp [input]⟩
      | ok i => exact ⟨w₃, by rw [io_bind_ok (io_mk_pure _ _)]; simp [input]; rfl⟩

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
    cases found : resolveManifest bytes.manifest with
    | error _ => rw [found] at ok; cases ok
    | ok resolution =>
      rw [found] at ok
      dsimp only at ok
      cases input : Stages.Input.ofPath path bytes.source with
      | error _ => rw [input] at ok; cases ok
      | ok i =>
        rw [input] at ok
        cases ok
        refine ⟨path, parsed, con, resolution.2, ?_⟩
        unfold Stages.Input.ofPath Stages.Input.resolve at input
        split at input
        · cases input
        · cases input; rfl

/-- A successful run on the bytes loaded them (`BuildBytes.load_ok`) and ran the registered chain on
the stage source they denote, at the profile the resolved manifest selects. -/
theorem BuildBytes.run_ok {backend : BackendKind} {route : Route} {target : Backend.LCB.Target}
    {bytes : BuildBytes} {resolution : Project.Resolution}
    {output : BackendOutput (productionProfile backend target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings))}
    (ran : bytes.run backend route target = .ok ⟨resolution, output⟩) :
    ∃ path, SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧ conFile path = true ∧
      Project.resolve bytes.manifest = .ok resolution ∧
      Driver.run (production (productionProfile backend target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings)))
        route (bytes.stageSource path) = .ok output := by
  unfold BuildBytes.run at ran
  cases loaded : bytes.load with
  | error _ => rw [loaded] at ran; cases ran
  | ok l =>
    rw [loaded] at ran
    obtain ⟨path, parsed, con, resolved, source⟩ := BuildBytes.load_ok loaded
    change ((Driver.run _ route l.input.stageSource).mapError _).bind _ = _ at ran
    cases r : Driver.run (production (productionProfile backend target
      (ssaWorkOf l.resolution.settings) (imageStackBytesOf l.resolution.settings))) route l.input.stageSource with
    | error _ => rw [r] at ran; cases ran
    | ok o =>
      rw [r] at ran
      cases ran
      exact ⟨path, parsed, con, resolved, source ▸ r⟩

/-- Conversely, a load and a registered run on the loaded input give the run on the bytes. Kernel
controls use it to evaluate the load and the run apart. -/
theorem BuildBytes.run_of_load {backend : BackendKind} {route : Route} {target : Backend.LCB.Target}
    {bytes : BuildBytes} {loaded : Loaded}
    {output : BackendOutput (productionProfile backend target (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))}
    (load : bytes.load = .ok loaded)
    (ran : Driver.run (production (productionProfile backend target
      (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))) route loaded.input.stageSource = .ok output) :
    bytes.run backend route target = .ok ⟨loaded.resolution, output⟩ := by
  unfold BuildBytes.run
  rw [load]
  change ((Driver.run _ route loaded.input.stageSource).mapError _).bind _ = _
  rw [ran]
  rfl


open System

/-- An `IO` action as a CLI step: its exception becomes a tool-failure refusal naming the
operation. -/
def toolIO {α : Type} (operation : String) (action : IO α) : ExceptT Refusal IO α :=
  ExceptT.mk do
    try
      return .ok (← action)
    catch e =>
      return .error (.toolFailure s!"{operation}: {e}")

/-! ## The CLI's reads (R-0760) -/

/-- The CLI's location of `SOURCE`: the canonical path of the file and of the project root (the
working directory), refused unless the file's canonical path is the root joined with `SOURCE`. -/
def BuildBytes.cliLocate (source : FilePath) : ExceptT Refusal IO (FilePath × FilePath) := do
  let path ← toolIO "resolve source path" (IO.FS.realPath source)
  let root ← toolIO "resolve project root" (IO.FS.realPath ".")
  unless path == root / source do
    throw (.usageError "source path must be canonical and project-relative")
  return (path, root)

/-- The CLI's read of the root manifest at the located root: `Concrete.toml`'s bytes or its
absence (`Project.readManifest`). `onRead` is told the bytes read. -/
def BuildBytes.cliReadManifest (onRead : ByteArray → IO Unit) (place : FilePath × FilePath) :
    ExceptT Refusal IO (Option ByteArray) :=
  ExceptT.mk do return (← Driver.Project.readManifest onRead (place.2 / "Concrete.toml")).mapError Refusal.manifest

/-- The CLI's read of the source file at the located path. -/
def BuildBytes.cliReadSource (place : FilePath × FilePath) : ExceptT Refusal IO ByteArray :=
  toolIO "read source" (IO.FS.readBinFile place.1)

/-- **`loadVia_reads` at the CLI's own reads.** When `concrete build SOURCE`'s three reads, run
in turn from the world `w₀`, return the place of the file, `manifest` (the bytes of
`Concrete.toml` or its absence) and `source` (the file's bytes), the CLI's loading, as
`selectBuild` runs it, returns `load` of `SOURCE`'s UTF-8 bytes, `manifest` and `source`. What
stays outside Lean is that the runtime runs these reads as their definitions state (the catalog's
Lean runtime premise). -/
theorem BuildBytes.loadCli_reads (source : FilePath) (onRead : ByteArray → IO Unit) {w₀ w₁ w₂ w₃ : Void IO.RealWorld}
    {place : FilePath × FilePath} {manifest : Option ByteArray} {bytes : ByteArray}
    (located : (BuildBytes.cliLocate source).run w₀ = .ok (.ok place) w₁)
    (manifestRead : (BuildBytes.cliReadManifest onRead place).run w₁ = .ok (.ok manifest) w₂)
    (sourceRead : (BuildBytes.cliReadSource place).run w₂ = .ok (.ok bytes) w₃) :
    ∃ w, (BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
        (BuildBytes.cliReadManifest onRead) BuildBytes.cliReadSource).run w₀ =
      .ok (BuildBytes.load ⟨source.toString.toUTF8, manifest, bytes⟩) w :=
  BuildBytes.loadVia_reads _ located manifestRead sourceRead

end Concrete.Driver
