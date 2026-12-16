import Concrete.Evidence.Digest
import Concrete.Lex
import Concrete.MIR
import ConcreteSpec.Spec.ProjectPolicy

/-! Project-file I/O at the compiler boundary: the root manifest is read once, then its pin gated and
the selected version's schema decoded (`decodeManifest`) and its identity taken (`resolve`), the
same function for `concrete build` and for certificate replay.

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

/-- What the root manifest's bytes determine, in the decided order
(docs/decisions.md#decided-2026-12-06-language-rules-pin): the byte envelope and the bounded,
version-independent TOML syntax; then the pin gate, which reads the root `language-rules-version`
alone (`Manifest.pin?`) and selects the language-rules version (`selectLanguage`), citing a missing
pin at the document and an unsupported one at its value; and only then the selected version's whole
schema (`Manifest.schemaOf?`). A manifest pinning a version this compiler does not declare is
refused for its pin whatever tables or keys it holds. -/
def decodeManifest (bytes : ByteArray) :
    Except ManifestRefusal (LanguageRulesVersion × Manifest.Settings) := do
  let text ← manifestText bytes
  let doc ← manifestDocument text
  let pin ← (Manifest.pin? doc).mapError ManifestRefusal.schema
  let span := (pin.map Manifest.Pin.span).getD ⟨0, 0⟩
  let version ← (selectLanguage supportedLanguage (.project (pin.map Manifest.Pin.version))).mapError
    (.languagePin · span)
  -- A selected version is declared, so it has a pin and a schema (`selectLanguage_ok`,
  -- `Manifest.schemaOf?_supported`); otherwise the pin is not one this compiler supports.
  let some accepted := pin | throw (.languagePin .missing span)
  let some schema := Manifest.schemaOf? version
    | throw (.languagePin (.unsupported version supportedLanguage) span)
  let settings ← (schema accepted doc).mapError ManifestRefusal.schema
  return (version, settings)

/-- Only an absent directory entry denotes single-file mode. Symlinks, inaccessible entries and
special files are refused. The read is bounded by one byte beyond the size limit.
`onRead` is told the bytes read, once, when the read returns them or refuses them for their size (then
the first `manifestByteLimit + 1`), so a CLI can locate a manifest refusal in them
(`Refusal.renderIn`); it returns nothing the result uses.

Open race (ISS-0183, audit 2026-12-11 N2): the entry's type is checked with `symlinkMetadata`
(`lstat`) and the file is then opened by path, without `O_NOFOLLOW` and without checking the opened
descriptor (`fstat`). A writer of the project directory who swaps the entry between the two calls
makes the read follow a symlink, or block on a FIFO. The bytes read are still the bytes the
manifest identity digests. Lean's standard library exposes neither flag nor call, and the fix (an
audited shim that opens with `O_NOFOLLOW | O_NONBLOCK` and checks `S_ISREG` on the descriptor)
needs native code, which this change does not add. -/
def readManifest (onRead : ByteArray → IO Unit) (path : System.FilePath) :
    IO (Except ManifestRefusal (Option ByteArray)) := do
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
        if remaining == 0 then
          onRead bytes
          return .error .size
        let block ← handle.read remaining.toUSize
        if block.isEmpty then break
        bytes := bytes ++ block
      onRead bytes
      return .ok (some bytes)
    catch e =>
      return .error (.read (toString e))

/-- The manifest a certificate's build identity records (`Certificate.BuildIdentity.manifest`):
`absent` in single-file mode, otherwise the evidence digest of the manifest's exact bytes in the
`manifest` domain (`Evidence.Digest.sha`, the one evidence hash route, computed by its list form
`Evidence.Digest.shaList`, which the kernel evaluates when replay resolves the manifest). Two
manifests whose bytes differ, whitespace included, record different identities unless SHA-256
collides (`Evidence.Digest.binding`). -/
inductive ManifestIdentity where
  | absent
  | present (digest : Evidence.Digest .manifest)
  deriving DecidableEq

/-- The identity of a manifest's bytes, or of their absence; none only for an input SHA-256
refuses (2^61 bytes or more), which the size limit already excludes. -/
def ManifestIdentity.of? : Option ByteArray → Option ManifestIdentity
  | none => some .absent
  | some bytes => (Evidence.Digest.shaList .manifest bytes.data.toList).map .present

/-- What resolving an invocation's project gives: the manifest's identity, the selected
language-rules version and the manifest's settings. -/
structure Resolution where
  identity : ManifestIdentity
  version : LanguageRulesVersion
  settings : Manifest.Settings

/-- The invocation's project configuration: the manifest's selected language-rules version and
settings (`decodeManifest`), and the manifest's identity. Single-file mode (`none`) selects the
supported version and has no settings. `concrete build` resolves the root manifest's bytes once,
before compilation, and certificate replay binds the recorded manifest identity, version and SSA
work limit to this same function of the replayed manifest's bytes. -/
def resolve : Option ByteArray → Except ManifestRefusal Resolution
  | none => do
    let version ← (selectLanguage supportedLanguage .standalone).mapError (.languagePin · ⟨0, 0⟩)
    return ⟨.absent, version, .standalone⟩
  | some bytes => do
    let (version, decoded) ← decodeManifest bytes
    let some identity := ManifestIdentity.of? (some bytes) | throw .size
    return ⟨identity, version, decoded⟩

/-- The document's assignment of `policy.max-stack-bytes`: its value and the span of its key. The
recognizer refuses a second assignment of a key; of several, the schema would keep the last, so this
reads the last. -/
def stackLimitIn? (entries : List Manifest.Entry) : Option (Nat × Manifest.ByteSpan) :=
  entries.reverse.findSome? fun entry =>
    if entry.path = Manifest.maxStackBytesPath then
      (Manifest.maxStackBytes? entry.value).map (·, entry.key)
    else none

/-- **The stack limit a manifest sets, and the key that sets it**: the value of
`policy.max-stack-bytes` and the recorded span of its key (the key's first segment), `none` when the
manifest is absent, does not decode or has no such key. For a manifest that resolves, the limit is the
resolved one (`stackLimitAt?_limit`). The stack-policy refusal cites the key
(`Concrete.Refusal.stackBudget`). -/
def stackLimitAt? (manifest : Option ByteArray) : Option (Nat × Manifest.ByteSpan) := do
  let text ← (manifestText (← manifest)).toOption
  stackLimitIn? (← (manifestDocument text).toOption).entries

/-- Every manifest the decoder accepts selects the supported version. -/
theorem decodeManifest_supported {bytes : ByteArray} {version : LanguageRulesVersion}
    {decoded : Manifest.Settings} (accepted : decodeManifest bytes = .ok (version, decoded)) :
    version = supportedLanguage := by
  unfold decodeManifest at accepted
  cases hText : manifestText bytes with
  | error _ => simp [hText, bind, Except.bind] at accepted
  | ok text =>
    cases hDoc : manifestDocument text with
    | error _ => simp [hText, hDoc, bind, Except.bind] at accepted
    | ok doc =>
      cases hPin : Manifest.pin? doc with
      | error _ => simp [hText, hDoc, hPin, Except.mapError, bind, Except.bind] at accepted
      | ok pin =>
        cases selected : selectLanguage supportedLanguage (.project (pin.map Manifest.Pin.version)) with
        | error _ =>
          simp [hText, hDoc, hPin, selected, Except.mapError, bind, Except.bind] at accepted
        | ok v =>
          have := selectLanguage_ok selected
          subst this
          cases pin with
          | none =>
            simp only [Option.map_none] at selected
            simp [hText, hDoc, hPin, selected, Except.mapError, bind, Except.bind,
              throw, throwThe, MonadExceptOf.throw] at accepted
          | some p =>
            simp only [hText, hDoc, hPin, selected, Except.mapError, bind, Except.bind,
              Manifest.schemaOf?_supported] at accepted
            cases hSchema : Manifest.schemaV0_1 p doc <;>
              simp [hSchema, pure, Except.pure] at accepted
            exact accepted.1.symm

/-- A manifest whose bytes decode to `version` and `decoded` and whose identity is `identity`
resolves to them. Controls use it to evaluate the decoding and the digest apart. -/
theorem resolve_ok {bytes : ByteArray} {decoded : Manifest.Settings} {version : LanguageRulesVersion}
    {identity : ManifestIdentity} (decodes : decodeManifest bytes = .ok (version, decoded))
    (hashed : ManifestIdentity.of? (some bytes) = some identity) :
    resolve (some bytes) = .ok ⟨identity, version, decoded⟩ := by
  simp [resolve, decodes, hashed, bind, Except.bind, pure, Except.pure]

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
    cases decoded : decodeManifest bytes with
    | error _ => simp [resolve, decoded, bind, Except.bind] at resolved
    | ok d =>
      cases identity : ManifestIdentity.of? (some bytes) with
      | none =>
        simp [resolve, decoded, identity, bind, Except.bind, throw, throwThe,
          MonadExceptOf.throw] at resolved
      | some m =>
        simp [resolve, decoded, identity, bind, Except.bind, pure, Except.pure] at resolved
        exact resolved ▸ decodeManifest_supported decoded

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
    cases decoded : decodeManifest bytes with
    | error _ => simp [resolve, decoded, bind, Except.bind] at resolved
    | ok d =>
      cases identity : ManifestIdentity.of? (some bytes) with
      | none =>
        simp [resolve, decoded, identity, bind, Except.bind, throw, throwThe,
          MonadExceptOf.throw] at resolved
      | some m =>
        simp [resolve, decoded, identity, bind, Except.bind, pure, Except.pure] at resolved
        rw [← resolved]

/-- Read the root manifest at `path` once (`onRead` as in `readManifest`) and resolve it. -/
def checkInvocation (onRead : ByteArray → IO Unit) (path : System.FilePath) :
    IO (Except ManifestRefusal Resolution) := do
  match ← readManifest onRead path with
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
-- The replay terms (`Concrete.Evidence.Replay`) and their controls evaluate `resolve` in the kernel,
-- so its equation lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.manifestDocument.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.manifestText.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.ManifestIdentity.of?.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.resolve.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.decodeManifest._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.decodeManifest.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.stackLimitIn?.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.Project.stackLimitAt?.eq_1
