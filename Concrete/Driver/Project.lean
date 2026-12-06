import Concrete.Artifact.Encoding
import Concrete.Lex
import Concrete.MIR
import ConcreteSpec.Spec.ProjectPolicy

/-! Project-file I/O at the compiler boundary: the root manifest is read once, then decoded against
the slice 0 schema (`Manifest.decode`) and its language selection checked (`resolve`), the same
function for `concrete build` and for certificate replay.

Discovery: the manifest is the file `Concrete.toml` in the project root, the directory
`concrete build` runs in (`checkInvocation`), and nothing else. No parent directory's manifest is
merged, and no environment variable or command-line option changes what it means
(docs/decisions.md#decided-2026-12-06-language-rules-pin). -/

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

/-- What the root manifest's bytes determine: the byte envelope, the bounded syntax and the
slice 0 schema (`Manifest.decode`), in that order. -/
def settings (bytes : ByteArray) : Except ManifestRefusal Manifest.Settings := do
  let text ← manifestText bytes
  let doc ← manifestDocument text
  (Manifest.decode doc).mapError ManifestRefusal.schema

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

/-- The manifest a certificate's build identity records (`Certificate.BuildIdentity.manifest`):
`absent` in single-file mode, otherwise the domain-separated SHA-256 of the manifest's exact bytes
(`Artifact.digest .manifest 0`), so any byte change, whitespace included, is another manifest. -/
inductive ManifestIdentity where
  | absent
  | present (sha256 : ByteArray)
  deriving DecidableEq

/-- The identity of a manifest's bytes, or of their absence; none only for an input SHA-256
refuses (2^61 bytes or more), which the size limit already excludes. -/
def ManifestIdentity.of? : Option ByteArray → Option ManifestIdentity
  | none => some .absent
  | some bytes => (Artifact.digest .manifest 0 bytes).map fun digest => .present digest.bytes

/-- What resolving an invocation's project gives: the manifest's identity, the selected
language-rules version and the manifest's settings. -/
structure Resolution where
  identity : ManifestIdentity
  version : LanguageRulesVersion
  settings : Manifest.Settings

/-- The invocation's project configuration: the manifest's settings, then the typed selection they
make passed to `selectLanguage` (docs/decisions.md#decided-2026-12-06-language-rules-pin), and the
manifest's identity. Single-file mode (`none`) selects the supported version and has no settings. A
missing pin is cited at the document, an unsupported one at its value. `concrete build` resolves
the root manifest's bytes once, before compilation, and certificate replay binds the recorded
manifest identity, version and SSA work limit to this same function of the replayed manifest's
bytes. -/
def resolve : Option ByteArray → Except ManifestRefusal Resolution
  | none => do
    let version ← (selectLanguage supportedLanguage .standalone).mapError (.languagePin · ⟨0, 0⟩)
    return ⟨.absent, version, ⟨none, none⟩⟩
  | some bytes => do
    let decoded ← settings bytes
    let span := (decoded.pin.map Manifest.Pin.span).getD ⟨0, 0⟩
    let version ← (selectLanguage supportedLanguage decoded.selection).mapError (.languagePin · span)
    let some identity := ManifestIdentity.of? (some bytes) | throw .size
    return ⟨identity, version, decoded⟩

/-- A manifest whose bytes decode to `decoded`, whose selection is accepted and whose identity is
`identity` resolves to them. Controls use it to evaluate the decoding and the digest apart. -/
theorem resolve_ok {bytes : ByteArray} {decoded : Manifest.Settings} {version : LanguageRulesVersion}
    {identity : ManifestIdentity} (decodes : settings bytes = .ok decoded)
    (selects : selectLanguage supportedLanguage decoded.selection = .ok version)
    (hashed : ManifestIdentity.of? (some bytes) = some identity) :
    resolve (some bytes) = .ok ⟨identity, version, decoded⟩ := by
  simp [resolve, decodes, selects, hashed, Except.mapError, bind, Except.bind, pure, Except.pure]

/-- Every resolution selects the supported version. -/
theorem resolve_supported {manifest : Option ByteArray} {resolution : Resolution}
    (resolved : resolve manifest = .ok resolution) : resolution.version = supportedLanguage := by
  cases manifest with
  | none =>
    cases selected : selectLanguage supportedLanguage .standalone with
    | error _ => simp [resolve, selected, Except.mapError, bind, Except.bind] at resolved
    | ok v =>
      simp [resolve, selected, Except.mapError, bind, Except.bind, pure, Except.pure] at resolved
      exact resolved ▸ selectLanguage_ok selected
  | some bytes =>
    cases decodedBytes : settings bytes with
    | error _ => simp [resolve, decodedBytes, bind, Except.bind] at resolved
    | ok s =>
      cases selected : selectLanguage supportedLanguage s.selection with
      | error _ => simp [resolve, decodedBytes, selected, Except.mapError, bind, Except.bind] at resolved
      | ok v =>
        cases identity : ManifestIdentity.of? (some bytes) with
        | none =>
          simp [resolve, decodedBytes, selected, identity, Except.mapError, bind, Except.bind,
            throw, throwThe, MonadExceptOf.throw] at resolved
        | some m =>
          simp [resolve, decodedBytes, selected, identity, Except.mapError, bind, Except.bind, pure,
            Except.pure] at resolved
          exact resolved ▸ selectLanguage_ok selected

/-- A resolution records the identity of the manifest it resolved. -/
theorem resolve_identity {manifest : Option ByteArray} {resolution : Resolution}
    (resolved : resolve manifest = .ok resolution) :
    ManifestIdentity.of? manifest = some resolution.identity := by
  cases manifest with
  | none =>
    cases selected : selectLanguage supportedLanguage .standalone with
    | error _ => simp [resolve, selected, Except.mapError, bind, Except.bind] at resolved
    | ok v =>
      simp [resolve, selected, Except.mapError, bind, Except.bind, pure, Except.pure] at resolved
      rw [← resolved]; rfl
  | some bytes =>
    cases decodedBytes : settings bytes with
    | error _ => simp [resolve, decodedBytes, bind, Except.bind] at resolved
    | ok s =>
      cases selected : selectLanguage supportedLanguage s.selection with
      | error _ => simp [resolve, decodedBytes, selected, Except.mapError, bind, Except.bind] at resolved
      | ok v =>
        cases identity : ManifestIdentity.of? (some bytes) with
        | none =>
          simp [resolve, decodedBytes, selected, identity, Except.mapError, bind, Except.bind,
            throw, throwThe, MonadExceptOf.throw] at resolved
        | some m =>
          simp [resolve, decodedBytes, selected, identity, Except.mapError, bind, Except.bind, pure,
            Except.pure] at resolved
          rw [← resolved]

/-- Read the root manifest at `path` once and resolve it. -/
def checkInvocation (path : System.FilePath) : IO (Except ManifestRefusal Resolution) := do
  match ← readManifest path with
  | .error e => return .error e
  | .ok manifest => return resolve manifest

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
-- `Concrete.Certificate` evaluates `resolve` in the kernel, so its equation lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.manifestDocument.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.manifestText.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.ManifestIdentity.of?.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.resolve.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.settings.eq_1
