import Concrete.Interfaces.Carriers
import ConcreteSpec.StageInterface
import ConcreteSpec.Spec.Manifest

def Concrete.Interfaces.FailureClass.exitCode : Concrete.Interfaces.FailureClass → UInt32
  | .refused => 1
  | .incomplete => 2
  | .internal => 4

namespace Concrete
open ConcreteSpec.Project
open ConcreteSpec.Core

inductive ManifestRefusal where
  | read (detail : String)
  | size
  | encoding (span : Manifest.ByteSpan)
  | invalid (error : Manifest.Error)
  /-- The recognized document's pin is not a canonical version string (`Manifest.pin?`), or the
  document fails the selected version's schema (`Manifest.schemaOf?`). -/
  | schema (error : Manifest.SchemaError)
  /-- The recognized manifest does not select the supported language-rules version, which the pin
  gate checks before any other key or table: its pin is missing, cited at the document (`⟨0, 0⟩`),
  or requests another version, cited at its value. -/
  | languagePin (refusal : PinRefusal) (span : Manifest.ByteSpan)
  deriving DecidableEq, Repr

/-- A natural number with its digits grouped in threes by commas, as in `64,000,000`. -/
def groupedDigits (n : Nat) : String :=
  let digits := (toString n).toList.reverse
  let rec group : List Char → List Char
    | a :: b :: c :: d :: rest => a :: b :: c :: ',' :: group (d :: rest)
    | rest => rest
  String.ofList (group digits).reverse

private def dotted (path : List String) : String := ".".intercalate path

private def describeValue : Manifest.Value → String
  | .integer value => toString value
  | .float => "a float"
  | .boolean _ => "a boolean"
  | .string _ => "a string"
  | .offsetDateTime => "an offset date-time"
  | .localDateTime => "a local date-time"
  | .localDate => "a local date"
  | .localTime => "a local time"
  | .array => "an array"
  | .inlineTable => "an inline table"

/-- Driver diagnostics for the pre-admission boundary. -/
def ManifestRefusal.code : ManifestRefusal → String
  | .read _ => "MANIFEST-READ"
  | .size => "MANIFEST-SIZE"
  | .encoding _ => "MANIFEST-ENCODING"
  | .invalid (.depth _) => "MANIFEST-DEPTH"
  | .invalid (.malformed _) | .invalid (.badValue _) | .invalid (.redefined ..) => "MANIFEST-SYNTAX"
  | .schema (.unknown ..) => "MANIFEST-KEY"
  | .schema (.languageRulesVersion ..) | .schema (.ssaWorkTicks ..)
  | .schema (.clauseValue ..) | .schema (.maxStackBytes ..) => "MANIFEST-VALUE"
  | .languagePin .. => "MANIFEST-PIN"

/-- Manifest diagnostics cite the exact registered rule for the refusal. -/
def ManifestRefusal.reference : ManifestRefusal → Option (RegisteredRule × Manifest.ByteSpan)
  | .size => some (⟨Manifest.sizeRule, by decide⟩, ⟨Manifest.byteLimit, Manifest.byteLimit + 1⟩)
  | .encoding span => some (⟨Manifest.encodingRule, by decide⟩, span)
  | .invalid (.depth span) => some (⟨Manifest.depthRule, by decide⟩, span)
  | .invalid (.malformed span) | .invalid (.badValue span) | .invalid (.redefined _ span) =>
    some (⟨Manifest.syntaxRule, by decide⟩, span)
  | .schema (.unknown _ span) => some (⟨Manifest.schemaItemRule, by decide⟩, span)
  | .schema (.languageRulesVersion _ span) =>
    some (⟨Manifest.languageRulesVersionValueRule, by decide⟩, span)
  | .schema (.ssaWorkTicks _ span) => some (⟨Manifest.ssaWorkTicksRule, by decide⟩, span)
  | .schema (.clauseValue _ _ span) => some (⟨Manifest.policyClauseValueRule, by decide⟩, span)
  | .schema (.maxStackBytes _ span) => some (⟨Manifest.maxStackBytesRule, by decide⟩, span)
  | .languagePin _ span => some (⟨languagePinRule, by decide⟩, span)
  | .read _ => none

def ManifestRefusal.ruleId (refusal : ManifestRefusal) : Option RuleId :=
  refusal.reference.map (·.1.val)

def ManifestRefusal.message : ManifestRefusal → String
  | .read detail => s!"cannot read Concrete.toml ({detail})"
  | .size => s!"Concrete.toml exceeds {Manifest.byteLimit} bytes"
  | .encoding _ => "Concrete.toml must be UTF-8"
  | .invalid (.depth _) => s!"Concrete.toml exceeds the nesting limit of {Manifest.depthLimit}"
  | .invalid (.malformed _) | .invalid (.badValue _) => "Concrete.toml is malformed"
  | .invalid (.redefined path _) => s!"Concrete.toml defines `{dotted path}` more than once"
  | .schema (.unknown (.table path) _) => s!"Concrete.toml has unknown table '[{dotted path}]'"
  | .schema (.unknown (.arrayTable path) _) =>
    s!"Concrete.toml has unknown array of tables '[[{dotted path}]]'"
  | .schema (.unknown (.key path) _) => s!"Concrete.toml has unknown key '{dotted path}'"
  | .schema (.languageRulesVersion ..) =>
    s!"Concrete.toml key '{dotted Manifest.languageRulesVersionPath}' must be a string in canonical \
      MAJOR.MINOR form, for example \"{supportedLanguage.canonical}\""
  | .schema (.ssaWorkTicks value _) =>
    s!"Concrete.toml: `{dotted Manifest.ssaWorkTicksPath}` must be an integer from 1 to \
      {groupedDigits Manifest.ssaWorkTicksMax}, found {describeValue value}"
  | .schema (.clauseValue key value _) =>
    s!"Concrete.toml: `{dotted key.path}` must be a boolean, found {describeValue value}"
  | .schema (.maxStackBytes value _) =>
    s!"Concrete.toml: `{dotted Manifest.maxStackBytesPath}` must be an integer from 1 to \
      {groupedDigits Manifest.maxStackBytesMax}, found {describeValue value}"
  | .languagePin .missing _ =>
    s!"Concrete.toml is missing required key '{dotted Manifest.languageRulesVersionPath}' \
      (supported value \"{supportedLanguage.canonical}\")"
  | .languagePin (.unsupported requested supported) _ =>
    s!"Concrete.toml key '{dotted Manifest.languageRulesVersionPath}' requests \
      \"{requested.canonical}\". This compiler supports \"{supported.canonical}\"."


open ConcreteSpec.StageInterface (RefusalCause ParserIssue Surface0Issue ParseRefusal
  MalformedCause UnsupportedCause FileSpan)

private def RefusalCause.code : RefusalCause → String
  | .lexical (.digitLimit _) _ => "RESOURCE"
  | .lexical .. => "SYNTAX"
  | .parser (.internal _) _ => "INTERNAL"
  | .parser .outsideProduction _ | .parser .nonDecimal _
  | .surface (.unexpectedEntry _) | .surface (.wildcard _) => "SLICE-0"
  | .parser .. => "SYNTAX"
  | .surface _ | .core .. => "CORE-CHECK"

/-- The text `span` covers in `source`: its file must be in `source`'s project, the span within
the file, nonempty and UTF-8. A renderer names a cited binder with it. -/
def spellingAt (source : ConcreteSpec.StageInterface.Source)
    (span : ConcreteSpec.StageInterface.FileSpan) : Option String := do
  let file ← source.project.fileAt span.file
  unless span.startOffset < span.endOffset && span.endOffset ≤ file.source.bytes.length do none
  let bytes := (file.source.bytes.drop span.startOffset).take (span.endOffset - span.startOffset)
  String.fromUTF8? ⟨(bytes.map UInt8.ofNat).toArray⟩

/-- The message of a source refusal. With the source it cites (`source`), a `LocalsUsed@1` refusal
names the binding by its spelling at the cited binding span (`spellingAt`); without it, or when
that span does not resolve, it gives the binding's position only. -/
private def RefusalCause.messageIn (source : Option ConcreteSpec.StageInterface.Source) :
    RefusalCause → String
  | .lexical (.encoding reason) span => s!"invalid source at byte {span.start}: {repr reason}"
  | .lexical (.digitLimit limit) span => s!"integer digit at byte {span.start} exceeds limit {limit}"
  | .lexical issue span =>
    let detail := match issue with
      | .integer .leadingZero => "leading zero in decimal integer"
      | .integer (.invalidSuffix suffix) => s!"invalid integer suffix '{ConcreteSpec.Surface0.scalarText suffix}'"
      | .integer (.missingDigits radix) => s!"missing digits in {repr radix} integer"
      | .string .unterminated => "unterminated string"
      | .string (.invalidEscape c) => s!"invalid string escape ({c})"
      | .string (.rawForbidden c) => s!"forbidden string character ({c})"
      | .byte .unterminated => "unterminated byte literal"
      | .byte (.invalidEscape c) => s!"invalid byte escape ({c})"
      | .byte (.invalidRaw c) => s!"forbidden byte character ({c})"
      | .comment => "forbidden comment character"
      | _ => "unexpected character"
    s!"{detail} at byte {span.start}"
  | .parser .unexpectedToken span => s!"unexpected token at byte {span.start}"
  | .parser .unexpectedEnd _ => "unexpected end of file"
  | .parser .trailingTokens _ => "trailing tokens"
  | .parser .outsideProduction _ => "not supported in slice 0: program uses a form outside the slice-0 fragment"
  | .parser .nonDecimal span => s!"not supported in slice 0: non-decimal integer at byte {span.start}"
  | .parser (.internal _) _ => "compiler failure: invalid parser transition"
  | .surface (.unexpectedEntry span) => s!"expected the entry point 'main' at byte {span.start}"
  | .surface (.wildcard span) => s!"wildcard binding at byte {span.start}"
  | .surface (.fallthrough _) => "checker refusal: reachable end of a u8 function (STMT-9)"
  | .surface (.unreachable span) =>
    s!"checker refusal: unreachable code (STMT-14) at {span.line}:{span.column}, bytes {span.start}..{span.stop}"
  | .surface (.integerSuffix span) => s!"checker refusal: integer suffix in an expected-type position at byte {span.start}"
  | .surface (.unknownLocal name span) => s!"checker refusal: unknown local '{name}' at byte {span.start}"
  | .surface (.duplicateBinder name span) => s!"checker refusal: duplicate binding '{name}' at byte {span.start}"
  | .surface (.reservedBinder name span) => s!"checker refusal: reserved binding '{name}' at byte {span.start}"
  | .core .slice0 _ related (.atPosition _ _ (.unusedBinding _)) =>
    match related.lookup ⟨"binding"⟩ with
    | some binding =>
      let named := match source.bind (spellingAt · binding) with
        | some name => s!" '{name}'"
        | none => ""
      s!"checker refusal: local binding{named} at {binding.line}:{binding.col} (byte {binding.startOffset}) is never read"
    | none => "checker refusal: a local binding is never read"
  | .core .slice0 primary _ (.atPosition _ _ .additionOverflowUnproven) =>
    s!"checker refusal: addition at {primary.line}:{primary.col} (byte {primary.startOffset}) is not proved to fit u8"
  | .core .slice0 primary _ (.atPosition _ _ (.literalOutOfRange ..))
  | .core .slice0 primary _ (.atPosition _ _ (.additionOperandType _ (.atomFailure (.outOfRange ..)))) =>
    s!"checker refusal: integer literal at {primary.line}:{primary.col} (byte {primary.startOffset}) does not fit u8"
  | .core .. => "checker refusal: Core check rejected the program"

instance : Repr RefusalCause where
  reprPrec cause prec := reprPrec (cause.rule, cause.primary) prec

/-- What a source resource limit of `concrete build` measures (`Driver/SourceLimits.lean`). -/
inductive SourceMeasure where
  /-- The number of tokens. -/
  | tokens
  /-- The depth of open `(` and `{` delimiters. -/
  | nesting
  deriving DecidableEq

inductive Refusal where
  | source (cause : RefusalCause)
  | path (failure : SourcePath.Refusal)
  | missingLocation (reason : ConcreteSpec.Admission.Refusal)
  | backendResource (backend resource : String) (measured limit : Nat)
  /-- The SSA checker attempted tick `attempted`, the first beyond the effective
  `budgets.ssa-work-ticks` limit `limit` (`Profile.maxSSAWork`). -/
  | ssaWork (backend : String) (attempted limit : Nat)
  /-- Post-link / policy stack-budget refusal (`[policy] max-stack-bytes`,
  `ConcreteSpec.Project.ClauseAccepted@1`, exit 1). -/
  | stackBudget (backend : String) (measured : Option Nat) (limit : Nat) (detail : String)
  /-- The lexed source leaves the `concrete build` limit `limit` on `measure` at the token `span`:
  its token count reaches `limit + 1` there, or its delimiter nesting does
  (`Slice0Rules.WithinLimit@1`, `RESOURCE`, exit 2; `Driver.sourceLimitRefusal`). -/
  | sourceLimit (measure : SourceMeasure) (span : ConcreteSpec.StageInterface.FileSpan) (limit : Nat)
  | backendProfile (backend reason : String)
  | toolFailure (reason : String)
  | manifest (refusal : ManifestRefusal)
  | usageError (message : String)
  | internal (message : String)
  deriving DecidableEq

def Refusal.code : Refusal → String
  | .source cause => RefusalCause.code cause
  | .path .. => "SYNTAX"
  | .missingLocation _ => "INTERNAL"
  | .backendResource .. | .ssaWork .. => "BACKEND-LIMIT"
  | .stackBudget .. => "POLICY"
  | .sourceLimit .. => "RESOURCE"
  | .backendProfile .. => "BACKEND-PROFILE"
  | .toolFailure _ => "TOOL-FAILURE"
  | .manifest refusal => refusal.code
  | .usageError _ => "USAGE"
  | .internal _ => "INTERNAL"

def Refusal.exitCode : Refusal → UInt32
  | .source (.parser (.internal _) _) | .missingLocation _ => 4
  | .source (.lexical (.digitLimit _) _) | .sourceLimit .. => 2
  | .source _ | .path .. | .manifest .. | .stackBudget .. => 1
  | .backendResource .. | .ssaWork .. | .backendProfile .. | .toolFailure _ => 2
  | .usageError _ => 3
  | .internal _ => 4

theorem admissionRefused_exitCode (c : ConcreteSpec.StageInterface.RefusalCause) :
    (Refusal.source c).exitCode =
      (Interfaces.StageFailure.admission (.refused c)).outcome.exitCode := by
  cases c <;> try rfl
  all_goals rename_i cause _; cases cause <;> rfl

theorem admissionMissingLocation_exitCode (r : ConcreteSpec.Admission.Refusal) :
    (Refusal.missingLocation r).exitCode =
      (Interfaces.StageFailure.admission (.missingLocation r)).outcome.exitCode := rfl

/-- The message of a refusal, rendered against the source it cites when the caller has it. -/
def Refusal.messageIn (source : Option ConcreteSpec.StageInterface.Source) : Refusal → String
  | .source cause => RefusalCause.messageIn source cause
  | .path .. => "expected a canonical project-relative source path"
  | .missingLocation _ => "compiler failure: missing source location for Core refusal"
  | .backendResource backend resource measured limit =>
    s!"incomplete ({backend} backend: {resource}: {measured} exceeds limit {limit})"
  | .ssaWork backend attempted limit =>
    s!"incomplete ({backend} backend: SSA checking: attempted tick {groupedDigits attempted} \
      exceeds `{".".intercalate Manifest.ssaWorkTicksPath}` = {groupedDigits limit} in `Concrete.toml`)"
  | .stackBudget backend (some measured) limit detail =>
    let extra := if detail.isEmpty then "" else s!" ({detail})"
    s!"{backend} backend: static stack bound {groupedDigits measured} bytes exceeds \
      `{".".intercalate Manifest.maxStackBytesPath}` = {groupedDigits limit} bytes{extra}"
  | .stackBudget backend none limit detail =>
    s!"{backend} backend: static stack bound not established ({detail}) against \
      `{".".intercalate Manifest.maxStackBytesPath}` = {groupedDigits limit} bytes"
  | .sourceLimit .nesting span limit =>
    s!"delimiter nesting at byte {span.startOffset} exceeds limit {limit}"
  | .sourceLimit .tokens span limit =>
    s!"token count at byte {span.startOffset} exceeds limit {groupedDigits limit}"
  | .backendProfile backend reason => s!"incomplete ({backend} backend: {reason})"
  | .toolFailure reason => s!"incomplete ({reason})"
  | .manifest refusal => refusal.message
  | .usageError msg => msg
  | .internal msg => "compiler failure: " ++ msg

/-- The message of a refusal, without its source. -/
def Refusal.message (refusal : Refusal) : String := refusal.messageIn none

/-- The rule citation carries a validated name and revision and matches the refusal. -/
structure Diagnostic where
  private mk ::
  refusal : Refusal
  rule : RegisteredRule

instance : Repr Refusal where
  reprPrec refusal prec := reprPrec refusal.message prec

/-- Where a refusal's citation points: a span of a source file, bytes of the `SOURCE` path, bytes of
`Concrete.toml`, or a backend's policy check. -/
inductive Refusal.Site where
  | file (span : ConcreteSpec.StageInterface.FileSpan)
  | path (start stop : Nat)
  | manifest (span : Manifest.ByteSpan)
  | policy (backend : String)

/-- The registered rule a refusal cites and where, as `render` prints them; `none` for a refusal
with no rule (a tool failure, a usage error, a resource limit, an internal error). -/
def Refusal.reference : Refusal → Option (RegisteredRule × Refusal.Site)
  | .source cause => some (cause.citation, .file cause.primary)
  | .path failure =>
    let reason := failure.violation.reason
    let loc := failure.violation.location
    let rule : RegisteredRule := ⟨reason.ruleId, by cases reason <;> decide⟩
    some (rule, .path loc.offset (min (loc.offset + 1) loc.stop))
  | .manifest detail => detail.reference.map fun (rule, span) => (rule, .manifest span)
  | .stackBudget backend .. =>
    some (⟨ConcreteSpec.Project.clauseRule, by decide⟩, .policy backend)
  | .sourceLimit _ span _ =>
    some (⟨⟨``ConcreteSpec.Core.Slice0Rules.WithinLimit, 1⟩, by decide⟩, .file span)
  | .missingLocation _ | .backendResource .. | .ssaWork .. | .backendProfile .. | .toolFailure _
  | .usageError _ | .internal _ => none

/-- The public renderer consumes the same citation as diagnostic validation. `source` is the
source the refusal's spans index, when the caller read it (`Refusal.messageIn`). -/
def Refusal.renderIn (source : Option ConcreteSpec.StageInterface.Source) (r : Refusal) :
    String := Id.run do
  let message := r.messageIn source
  let detail := if r.code == "SYNTAX" then s!"{r.code.toLower} error: {message}" else message
  let base := s!"{r.code}: {detail}"
  let some (rule, location) := r.reference | return base
  let whereAt := match location with
    | .file s => s!", file {s.file.index}, bytes {s.startOffset}..{s.endOffset}"
    | .path start stop => s!", path, bytes {start}..{stop}"
    | .manifest span => s!", Concrete.toml, bytes {span.start}..{span.stop}"
    | .policy backend => s!", {backend}"
  return s!"{base} [rule {rule.val.name}@{rule.val.rev}{whereAt}]"

/-- The renderer without the source: a `LocalsUsed@1` refusal gives the binding's position only. -/
def Refusal.render (r : Refusal) : String := r.renderIn none

/-- A transported citation must equal the producer's exact rule and revision. -/
def Refusal.diagnosticAt (refusal : Refusal) (rule : RuleId) : Option Diagnostic := do
  let (registered, _) ← refusal.reference
  if registered.val = rule then return ⟨refusal, registered⟩ else none

def Refusal.diagnostic (refusal : Refusal) (name : Lean.Name) : Option Diagnostic := do
  let registered ← referenceRule name
  refusal.diagnosticAt registered.val

theorem Refusal.source_diagnosticAt_iff (cause : RefusalCause) (rule : RuleId) :
    ((Refusal.source cause).diagnosticAt rule).isSome = true ↔ rule = cause.rule := by
  change (if cause.rule = rule then some ⟨.source cause, cause.citation⟩ else (none : Option Diagnostic)).isSome =
    true ↔ rule = cause.rule
  cases decEq cause.rule rule with
  | isTrue same =>
    rw [ite_eq_left same]
    exact ⟨fun _ => same.symm, fun _ => rfl⟩
  | isFalse same =>
    rw [ite_eq_right same]
    exact ⟨nofun, fun h => (same h.symm).elim⟩

theorem Refusal.stackBudget_diagnosticAt_iff (backend : String) (measured : Option Nat)
    (limit : Nat) (detail : String) (rule : RuleId) :
    ((Refusal.stackBudget backend measured limit detail).diagnosticAt rule).isSome = true ↔
      rule = ConcreteSpec.Project.clauseRule := by
  change (if ConcreteSpec.Project.clauseRule = rule then
      some ⟨.stackBudget backend measured limit detail,
        ⟨ConcreteSpec.Project.clauseRule, by decide⟩⟩
    else (none : Option Diagnostic)).isSome = true ↔
      rule = ConcreteSpec.Project.clauseRule
  cases decEq ConcreteSpec.Project.clauseRule rule with
  | isTrue same =>
    rw [ite_eq_left same]
    exact ⟨fun _ => same.symm, fun _ => rfl⟩
  | isFalse same =>
    rw [ite_eq_right same]
    exact ⟨nofun, fun h => (same h.symm).elim⟩

/-- Project a grammar-level `ParseRefusal` into the shared `RefusalCause` carrier.
Stream-coordinate violations (`ParseRefusal.invalidStream`) precede grammar
execution and have no `ParserIssue`. -/
def RefusalCause.ofParseRefusal? (refusal : ParseRefusal) : Option RefusalCause :=
  refusal.toParserIssue?.map fun issue => .parser issue refusal.span.surface

private def locationRuleLabel : SourcePathSpan.LocationRefusal → String
  | .unknownFile => "ConcreteSpec.Core.SourcePathSpan.SlotResolves@1"
  | .reversedRange => "ConcreteSpec.Core.SourcePathSpan.OrderedOffsets@2"
  | .pastEnd _ => "ConcreteSpec.Core.SourcePathSpan.EndInSource@2"
  | .wrongLine _ => "ConcreteSpec.Core.SourcePathSpan.LineMatches@2"
  | .wrongColumn _ => "ConcreteSpec.Core.SourcePathSpan.ColumnMatches@2"

/-- Transport any typed `ParseRefusal` from `ConcreteSpec.StageInterface` into
the driver's single `Refusal` renderer (`Refusal.render`), retaining the exact
rule revision (`Parsed@1`, `AdmittedProduction@3`, `DecimalLiteral@1`) and span. -/
def Refusal.ofParseRefusal : ParseRefusal → Refusal
  | .invalidStream span reason =>
    .internal s!"invalid token stream location at file {span.file.index}, bytes {span.startOffset}..{span.endOffset} [rule {locationRuleLabel reason}]"
  | .malformed _ .unexpectedToken span => .source (.parser .unexpectedToken span.surface)
  | .malformed _ .unexpectedEnd span => .source (.parser .unexpectedEnd span.surface)
  | .malformed _ .trailingTokens span => .source (.parser .trailingTokens span.surface)
  | .unsupported _ (.production _) span _ => .source (.parser .outsideProduction span.surface)
  | .unsupported _ (.nonDecimal _) span _ => .source (.parser .nonDecimal span.surface)

theorem RefusalCause.ofParseRefusal?_primary {refusal : ParseRefusal} {cause : RefusalCause}
    (h : RefusalCause.ofParseRefusal? refusal = some cause) :
    cause.primary = refusal.span := by
  unfold RefusalCause.ofParseRefusal? at h
  cases hi : refusal.toParserIssue? with
  | none => rw [hi] at h; cases h
  | some issue =>
    rw [hi] at h
    cases Option.some.inj h
    cases refusal.span
    rfl

theorem RefusalCause.ofParseRefusal?_malformed (rule : RegisteredRule) (cause : MalformedCause)
    (span : FileSpan) :
    ∃ issue,
      RefusalCause.ofParseRefusal? (.malformed rule cause span) = some (.parser issue span.surface) ∧
      (RefusalCause.parser issue span.surface).rule = ⟨``Slice0Rules.Parsed, 1⟩ ∧
      (RefusalCause.parser issue span.surface).primary = span := by
  cases cause with
  | unexpectedToken => exact ⟨.unexpectedToken, rfl, rfl, by cases span; rfl⟩
  | unexpectedEnd => exact ⟨.unexpectedEnd, rfl, rfl, by cases span; rfl⟩
  | trailingTokens => exact ⟨.trailingTokens, rfl, rfl, by cases span; rfl⟩

theorem RefusalCause.ofParseRefusal?_unsupported_production (rule : RegisteredRule)
    (id : ConcreteSpec.GrammarData.ProductionId) (span : FileSpan)
    (required : ConcreteSpec.StageInterface.Slice) :
    RefusalCause.ofParseRefusal? (.unsupported rule (.production id) span required) =
        some (.parser .outsideProduction span.surface) ∧
      (RefusalCause.parser .outsideProduction span.surface).rule = ⟨``Slice0Rules.AdmittedProduction, 3⟩ ∧
      (RefusalCause.parser .outsideProduction span.surface).primary = span :=
  ⟨rfl, rfl, by cases span; rfl⟩

theorem RefusalCause.ofParseRefusal?_unsupported_nonDecimal (rule : RegisteredRule)
    (radix : ConcreteSpec.Surface0.Radix) (span : FileSpan)
    (required : ConcreteSpec.StageInterface.Slice) :
    RefusalCause.ofParseRefusal? (.unsupported rule (.nonDecimal radix) span required) =
        some (.parser .nonDecimal span.surface) ∧
      (RefusalCause.parser .nonDecimal span.surface).rule = ⟨``Slice0Rules.DecimalLiteral, 1⟩ ∧
      (RefusalCause.parser .nonDecimal span.surface).primary = span :=
  ⟨rfl, rfl, by cases span; rfl⟩

theorem Refusal.ofParseRefusal_eq_source {refusal : ParseRefusal} {cause : RefusalCause}
    (h : RefusalCause.ofParseRefusal? refusal = some cause) :
    Refusal.ofParseRefusal refusal = .source cause := by
  cases refusal with
  | invalidStream _ _ => cases h
  | malformed _ c _ =>
    cases c <;> cases h <;> rfl
  | unsupported _ c _ _ =>
    cases c <;> cases h <;> rfl

theorem Refusal.ofParseRefusal_diagnosticAt_iff {refusal : ParseRefusal} {cause : RefusalCause}
    (h : RefusalCause.ofParseRefusal? refusal = some cause) (rule : RuleId) :
    ((Refusal.ofParseRefusal refusal).diagnosticAt rule).isSome = true ↔ rule = cause.rule := by
  rw [Refusal.ofParseRefusal_eq_source h]
  exact Refusal.source_diagnosticAt_iff cause rule

end Concrete
