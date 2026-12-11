import Concrete.Lex
import Concrete.Parse

namespace Concrete.Stages

open ConcreteSpec.Core SourcePathSpan

/-- A compilation input resolved against the project table that owns its file ID. -/
structure Input where
  project : Project
  fileId : FileId
  file : File
  loaded : project.fileAt fileId = some file

def Input.path (input : Input) : String := input.file.path.render.text

def Input.source (input : Input) : ByteArray := ⟨input.file.source.toBytes.toArray⟩

/-- Project-scoped stage source of `slice` for the certified front end. -/
def Input.stageSourceFor (input : Input) (slice : ConcreteSpec.StageInterface.Slice) :
    ConcreteSpec.StageInterface.Source :=
  ⟨input.project, input.fileId, slice⟩

/-- Project-scoped Slice 0 stage source for the certified front end. -/
def Input.stageSource (input : Input) : ConcreteSpec.StageInterface.Source :=
  input.stageSourceFor ConcreteSpec.StageInterface.slice0

/-- Resolve the exact file that supplies this compilation's bytes. -/
def Input.resolve (project : Project) (fileId : FileId) : Except Refusal Input :=
  match found : project.fileAt fileId with
  | none => .error (.internal s!"unknown project file ID {fileId.index}")
  | some file => .ok ⟨project, fileId, file, found⟩

def Input.parsePath (path : String) : Except Refusal SourcePath :=
  (SourcePath.parse (.ofBytes path.toUTF8.data.toList)).mapError Refusal.path

def Input.ofPath (path : SourcePath) (bytes : ByteArray) : Except Refusal Input :=
  Input.resolve (.singleton path (.ofBytes bytes.data.toList)) ⟨0⟩

/-- Load a single source file using the same table representation as multi-file builds. -/
def Input.load (path : String) (bytes : ByteArray) : Except Refusal Input := do
  Input.ofPath (← Input.parsePath path) bytes

/-- Use the loaded file's coordinate index, including for a trivia-only source. -/
def fileEnd (file : File) (id : FileId) : ConcreteSpec.Surface0.Span :=
  let pos := file.positionAt file.length (Nat.le_refl _)
  ConcreteSpec.Surface0.Position.span pos pos id

def Input.eof (input : Input) := fileEnd input.file input.fileId

end Concrete.Stages
