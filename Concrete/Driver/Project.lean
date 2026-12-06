import Concrete.Lex
import Concrete.MIR
import ConcreteSpec.Spec.ProjectPolicy

/-! Project-file I/O at the compiler boundary: the root manifest is read once, then decoded against
the slice 0 schema (`Manifest.decode`) and its language selection checked. -/

namespace Concrete.Driver.Project
open ConcreteSpec.Core (PackageId FnId)
open ConcreteSpec.Project

def manifestByteLimit : Nat := Manifest.byteLimit

def manifestDepthLimit : Nat := Manifest.depthLimit

/-- Validate the byte envelope before any decoder can inspect it. -/
def manifestText (bytes : ByteArray) : Except ManifestRefusal String := do
  if ¬ Manifest.SizeAccepted bytes.size then throw .size
  match Lex.decodeUtf8 bytes.data.toList with
  | .ok scalars => return ConcreteSpec.Surface0.scalarText scalars
  | .error error => throw (.encoding ⟨error.offset, min (error.offset + 1) bytes.size⟩)


/-- Recognize the bounded syntax supported by the configuration boundary, returning the
document's table headers and assignments. -/
def manifestDocument (text : String) : Except ManifestRefusal Manifest.Document :=
  if ¬ Manifest.SizeAccepted text.utf8ByteSize then .error .size
  else (Manifest.parse manifestDepthLimit text).mapError ManifestRefusal.invalid

/-- Check the bounded syntax supported by the configuration boundary. -/
def parseManifest (text : String) : Except ManifestRefusal Unit :=
  (manifestDocument text).map fun _ => ()

/-- What the root manifest's bytes determine, or what single-file mode (`none`) determines:
the byte envelope, the bounded syntax and the slice 0 schema (`Manifest.decode`), in that order.
The compiler applies its defaults to the result (`Driver.ssaWorkOf`). Certificate replay binds
the recorded profile to this same function of the manifest bytes. -/
def settings : Option ByteArray → Except ManifestRefusal Manifest.Settings
  | none => .ok ⟨none⟩
  | some bytes => do
    let text ← manifestText bytes
    let doc ← manifestDocument text
    (Manifest.decode doc).mapError ManifestRefusal.schema

/-- The language selection of an invocation: a manifest must pin the supported version, and
single-file mode selects it. No key supplies the pin until its spelling is reviewed (R-0603), so
a schema-valid manifest refuses with the missing pin. -/
def selection : Option ByteArray → LanguageSelection
  | none => .standalone
  | some _ => .project none

/-- Only an absent directory entry denotes single-file mode. Symlinks, inaccessible entries and
special files are refused. The read is bounded by one byte beyond the size limit. -/
def readManifest (path : System.FilePath) : IO (Except ManifestRefusal (Option ByteArray)) := do
  let metadata ← path.symlinkMetadata.toBaseIO
  match metadata with
  | .error (.noFileOrDirectory ..) => return .ok none
  | .error e => return .error (.read (toString e))
  | .ok entry =>
    if entry.type != .file then return .error (.read "expected a regular file")
    try
      let handle ← IO.FS.Handle.mk path .read
      let mut bytes := ByteArray.empty
      repeat
        let remaining := manifestByteLimit + 1 - bytes.size
        if remaining == 0 then return .error .size
        let block ← handle.read remaining.toUSize
        if block.isEmpty then break
        bytes := bytes ++ block
      return .ok (some bytes)
    catch e =>
      return .error (.read (toString e))

/-- The invocation's project configuration, decoded once: the manifest's settings, then its
language selection. -/
def resolve (manifest : Option ByteArray) :
    Except ManifestRefusal (LanguageRulesVersion × Manifest.Settings) := do
  let decoded ← settings manifest
  let version ← (selectLanguage supportedLanguage (selection manifest)).mapError
    ManifestRefusal.languagePin
  return (version, decoded)

/-- Read the root manifest at `path` once and resolve it. -/
def checkInvocation (path : System.FilePath) :
    IO (Except ManifestRefusal (Option ByteArray × LanguageRulesVersion × Manifest.Settings)) := do
  match ← readManifest path with
  | .error e => return .error e
  | .ok manifest => return (resolve manifest).map (manifest, ·)

/-- Slice 0 MIR contains a single straight-line function. Classify its operations exhaustively
so that adding an operation requires revisiting the policy facts. Stack usage requires backend
evidence, so it is explicitly unknown here. -/
def mirFacts (id : FnId) (program : MIR.Program) : FunctionFacts :=
  let straightLine := program.body.all fun assignment =>
    match assignment.op with
    | .copy _ | .add .. => true
  ⟨id, .established (!straightLine) [] .function, .established (!straightLine) [] .function,
    .established (!straightLine) [] .function, .established straightLine [] .function,
    .unknown .function⟩

/-- A coverage entry records the complete conjunction checked for the function. -/
structure Coverage where
  function : FnId
  requirements : List Requirement
  deriving Repr

/-- Consumer requirements are inherited without allowing a lower scope to remove or weaken them.
An absent function inventory must fail closed even when no local violation has been observed. -/
inductive Scope where
  | unresolved (package : PackageId)
  | resolved (requirements : List Requirement) (functions : List FunctionFacts)
      (dependencies : List Scope)
  deriving Repr

inductive ScopeRefusal where
  | unresolved (package : PackageId)
  | policy (refusal : PolicyRefusal)
  deriving Repr

def checkScope (inherited : List Requirement) : Scope → Except ScopeRefusal (List Coverage)
  | .unresolved name => .error (.unresolved name)
  | .resolved requirements functions dependencies => do
    let effective := inherited ++ requirements
    for facts in functions do
      for requirement in effective do
        (checkClause requirement facts).mapError ScopeRefusal.policy
    return functions.map (fun f => ⟨f.name, effective⟩) ++ (← visit effective dependencies)
where
  visit (effective : List Requirement) : List Scope → Except ScopeRefusal (List Coverage)
    | [] => .ok []
    | dependency :: rest => do
      return (← checkScope effective dependency) ++ (← visit effective rest)

end Concrete.Driver.Project

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Certificate` evaluates `settings` in the kernel, so its equation lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.manifestDocument.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.manifestText.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.settings.eq_1
