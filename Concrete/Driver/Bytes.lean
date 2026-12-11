import Concrete.Driver.Project
import Concrete.Driver.Registry

/-!
# The bytes one slice-0 `concrete build` reads, and the run on them

`concrete build SOURCE.con` reads three byte sequences (`BuildBytes`): the bytes of the `SOURCE`
argument, the bytes of the root manifest `Concrete.toml` (or its absence) and the bytes of the
source file. Slice 0 builds one source file: its project inventory is that one path with that
file's bytes, loaded as a single-file project table (`Stages.Input.ofPath`).

`BuildBytes.load` is the pure part of the CLI's loading, in the CLI's order (`selectBuild`): path
admission over the argument's exact bytes (`SourcePath.parse`, whose rules include that every
byte is ASCII, so ill-formed UTF-8 is refused; `SourcePath.parse_iff`), then the manifest's
resolution (`Project.resolve`: the byte envelope, UTF-8 decoding, the bounded TOML syntax, the pin
gate, the schema and the identity), then loading the file's bytes as the project's only file.
`BuildBytes.run` runs the registered chain of `backend` on `route` from those bytes, at the
production profile whose SSA work limit the manifest selects (`ssaWorkOf`). Source-file UTF-8
decoding is the lexer's (`Concrete.Lex.decodeUtf8_sound`, `Concrete.Lex.decodeUtf8_complete`).

What `selectBuild` adds around these functions is I/O and refusals only: reading the argument
(`IO.FS.realPath` and the canonical-path check), the manifest (`Project.readManifest`, which
refuses symlinks, special files and oversized reads) and the file (`IO.FS.readBinFile`), and the
`.con` extension check. None of them changes a value `load` computes; a successful CLI build has
loaded `BuildBytes.load` of the bytes it read (`load_eq_cli`) and built `Driver.build` on it
(`cliClaims_build`), which is `BuildBytes.run` on the checked route (`run_checked`). That the
three reads return the files' contents is outside the Lean model: the catalog's `P_lean_runtime`
covers it only through its general clause that the runtime faithfully runs `concrete`, and its
statement does not name these reads. The `SOURCE` argument reaches `selectBuild` as a Lean
`String`, so `path` is that string's UTF-8 encoding (`load_eq_cli`), not the raw argument bytes.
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

/-- The CLI's loading of the bytes it read, in its order: path admission, the manifest's
resolution, then the source file as the project's only file. -/
def BuildBytes.load (bytes : BuildBytes) : Except Refusal Loaded := do
  let path ← (SourcePath.parse (.ofBytes bytes.path.data.toList)).mapError Refusal.path
  let resolution ← (Project.resolve bytes.manifest).mapError Refusal.manifest
  let input ← Stages.Input.ofPath path bytes.source
  return ⟨resolution, input⟩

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

/-- `load` is the CLI's three pure steps on the bytes it read: `Stages.Input.parsePath` on the
`SOURCE` argument, the resolution `Project.checkInvocation` applies to the manifest it read, and
`Stages.Input.ofPath` on the file's bytes. -/
theorem load_eq_cli (source : String) (manifest : Option ByteArray) (file : ByteArray) :
    BuildBytes.load ⟨source.toUTF8, manifest, file⟩ = (do
      let path ← Stages.Input.parsePath source
      let resolution ← (Project.resolve manifest).mapError Refusal.manifest
      let input ← Stages.Input.ofPath path file
      return ⟨resolution, input⟩) := rfl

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

/-- A successful load admitted the argument's bytes as a path, resolved the manifest's bytes, and
loaded the file's bytes as the only file of the project that path and those bytes denote. -/
theorem BuildBytes.load_ok {bytes : BuildBytes} {loaded : Loaded} (ok : bytes.load = .ok loaded) :
    ∃ path, SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      Project.resolve bytes.manifest = .ok loaded.resolution ∧
      loaded.input.stageSource = bytes.stageSource path := by
  unfold BuildBytes.load at ok
  cases parsed : SourcePath.parse (.ofBytes bytes.path.data.toList) with
  | error _ => simp [parsed, Except.mapError, bind, Except.bind] at ok
  | ok path =>
    cases resolved : Project.resolve bytes.manifest with
    | error _ => simp [parsed, resolved, Except.mapError, bind, Except.bind] at ok
    | ok resolution =>
      simp only [parsed, resolved, Except.mapError, bind, Except.bind] at ok
      cases input : Stages.Input.ofPath path bytes.source with
      | error _ => rw [input] at ok; cases ok
      | ok i =>
        rw [input] at ok
        cases ok
        refine ⟨path, rfl, rfl, ?_⟩
        unfold Stages.Input.ofPath Stages.Input.resolve at input
        split at input
        · cases input
        · cases input; rfl

/-- A successful run on the bytes loaded them (`BuildBytes.load_ok`) and ran the registered chain on
the stage source they denote, at the profile the resolved manifest selects. -/
theorem BuildBytes.run_ok {backend : BackendKind} {route : Route} {target : Backend.LCB.Target}
    {bytes : BuildBytes} {resolution : Project.Resolution}
    {output : BackendOutput (productionProfile backend target (ssaWorkOf resolution.settings))}
    (ran : bytes.run backend route target = .ok ⟨resolution, output⟩) :
    ∃ path, SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      Project.resolve bytes.manifest = .ok resolution ∧
      Driver.run (production (productionProfile backend target (ssaWorkOf resolution.settings)))
        route (bytes.stageSource path) = .ok output := by
  unfold BuildBytes.run at ran
  cases loaded : bytes.load with
  | error _ => rw [loaded] at ran; cases ran
  | ok l =>
    rw [loaded] at ran
    obtain ⟨path, parsed, resolved, source⟩ := BuildBytes.load_ok loaded
    change ((Driver.run _ route l.input.stageSource).mapError _).bind _ = _ at ran
    cases r : Driver.run (production (productionProfile backend target
      (ssaWorkOf l.resolution.settings))) route l.input.stageSource with
    | error _ => rw [r] at ran; cases ran
    | ok o =>
      rw [r] at ran
      cases ran
      exact ⟨path, parsed, resolved, source ▸ r⟩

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
