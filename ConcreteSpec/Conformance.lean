import ConcreteSpec.Spec.Rules
import ConcreteSpec.Spec.Manifest
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.StageInterface
import ConcreteSpec.Proofs.CoreRefusal
import ConcreteSpec.Proofs.Surface1Preparation

/-!
# The conformance suite format (R-0425)

A conformance case names its rules, its exact fixture bytes (the source and, optionally, the
project's `Concrete.toml`) and its expected outcome: the program's exit status, an explicit abort
at its written call, or a refusal with its rule and revision, kind, primary location and labelled
related locations (docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite, Q4).

This typed Lean data is authoritative. The published form is deterministic, versioned JSONL
derived from it (`ConcreteChecks/Conformance/Export.lean`, gated against the checked-in
`tests/slice1/conformance.jsonl` for staleness): one header record carrying `suiteSchema`,
`Core.specVersion` and the language-rules version, then one record per case.

**What a case means** (`Case.holds`). Under the Lean semantics, given the source program its bytes
denote:

* a manifest, if present, is decoded under the 0.1 schema at slice 1's stage
  (`Manifest.decodeWith Manifest.schemaV0_1Slice1`); a refusal there is the case's outcome, and an
  accepted manifest must decode to the case's expected policy (`Case.policy`: the clauses it
  requires and its stack budget);
* otherwise the source's outcome is the refusal admission owes it (`owed`: the first failing
  written preparation check, else the earliest Core refusal of the prepared program rendered at its
  typed selectors, which is `StageInterface.FirstApplicableRefusal` by `owed_sound`), or, when
  admitted, the source semantics' terminal (`Slice1Source.run`).

Which source program the bytes denote is the parser's to say: `Case.holds` takes it as an argument,
so a runner supplies a front end whose soundness ties it to the specification's lexing and
derivation relations (`Surface0.Lexes`, `Surface1.Derives`). A case whose bytes do not parse does
not hold; this suite has no lexical or syntax cases (slice 0's corpus owns those rules).
-/

namespace ConcreteSpec.Conformance
open ConcreteSpec.Core (RuleId RegisteredRule SourceText)
open ConcreteSpec.StageInterface (RefusalCause FileSpan AdmissionView CoreContext)
open ConcreteSpec.Project.Manifest (SchemaError)

/-- The version of the suite's record schema, bumped by every change to the records' shape. -/
def suiteSchema : Nat := 2

/-- The fixture file a location is in. -/
inductive File where
  | source
  | manifest
  deriving DecidableEq, Repr

/-- The file name a runner writes each fixture to, relative to the project root. -/
def File.name : File → String
  | .source => "main.con"
  | .manifest => "Concrete.toml"

/-- A half-open byte range in one fixture. -/
structure Span where
  file : File
  start : Nat
  stop : Nat
  deriving DecidableEq, Repr

/-- A labelled related location. -/
structure Related where
  label : String
  span : Span
  deriving DecidableEq, Repr

/-- A case's expected outcome. -/
inductive Expectation where
  /-- Admitted, and the program returns this exit status. -/
  | returns (status : Nat)
  /-- Admitted, and the program aborts at this `abort` call. -/
  | aborts (call : Span)
  /-- Refused citing `rule`, with the refusal's kind, primary location and related locations. -/
  | refused (rule : RegisteredRule) (kind : String) (primary : Span) (related : List Related)
  deriving DecidableEq

/-- What an accepted manifest's policy table decodes to: the clauses it requires, in
`Manifest.PolicyKey.all` order, and its stack budget, if written. -/
structure Policy where
  clauses : List Project.Clause
  maxStackBytes : Option Nat
  deriving DecidableEq, Repr

/-- A conformance case. `base` names the admitted case a rule-breaking mutant edits by one line.
`policy` is what the manifest decodes to when it is accepted (none without a manifest, or when the
manifest is refused). The rules a case exercises are derived from the suite (`Suite.exercised`),
not written by hand. -/
structure Case where
  id : String
  base : Option String
  source : String
  manifest : Option String
  policy : Option Policy
  expect : Expectation
  deriving DecidableEq

/-- A versioned suite of cases for one slice. -/
structure Suite where
  slice : Nat
  cases : List Case

/-! ### Refusal kinds -/

/-- The kind of a Core obligation's failure, one kebab-case tag per `Admission.Reason`. -/
def reasonKind : Admission.Reason → String
  | .literalOutOfRange .. => "literal-out-of-range"
  | .expressionType .. => "expression-type"
  | .additionOverflowUnproven => "addition-overflow-unproven"
  | .unknownBinding _ => "unknown-binding"
  | .movedBinding _ => "moved-binding"
  | .copyOfLinear _ => "copy-of-linear"
  | .moveOfCopy _ => "move-of-copy"
  | .additionOperandType .. => "addition-operand-type"
  | .additionTypeMismatch .. => "addition-type-mismatch"
  | .structFieldType .. => "struct-field-type"
  | .unknownStructField .. => "unknown-struct-field"
  | .missingStructField .. => "missing-struct-field"
  | .unknownStruct _ => "unknown-struct"
  | .discardLinear _ => "discard-linear"
  | .duplicatePatternField .. => "duplicate-pattern-field"
  | .unknownPatternField .. => "unknown-pattern-field"
  | .missingPatternField .. => "missing-pattern-field"
  | .repeatedPatternBinder _ => "repeated-pattern-binder"
  | .patternBinderAlreadyBound _ => "pattern-binder-already-bound"
  | .duplicateStructInitializer .. => "duplicate-struct-initializer"
  | .duplicateBinding _ => "duplicate-binding"
  | .unusedBinding _ => "unused-binding"
  | .liveLinearBinding _ => "live-linear-binding"

/-- The kind of a located refusal: its Core reason, its declaration refusal, or the surface issue,
lexical or parser failure. -/
def RefusalCause.kind : RefusalCause → String
  | .lexical .. => "lexical"
  | .parser .. => "parser"
  | .surface (.unexpectedEntry _) => "unexpected-entry"
  | .surface (.wildcard _) => "wildcard"
  | .surface (.fallthrough _) => "fallthrough"
  | .surface (.unreachable _) => "unreachable"
  | .surface (.integerSuffix _) => "integer-suffix"
  | .surface (.unknownLocal ..) => "unknown-local"
  | .surface (.duplicateBinder ..) => "duplicate-binder"
  | .surface (.reservedBinder ..) => "reserved-binder"
  | .core _ _ _ (.duplicateStructName ..) => "duplicate-struct-name"
  | .core _ _ _ (.duplicateDeclaredField ..) => "duplicate-declared-field"
  | .core _ _ _ (.reservedStructName ..) => "reserved-struct-name"
  | .core _ _ _ (.atPosition _ _ reason) => reasonKind reason

/-- The kind of a manifest refusal. -/
def manifestKind : Project.Manifest.Refusal → String
  | .size => "manifest-size"
  | .invalid (.depth _) => "manifest-depth"
  | .invalid _ => "manifest-invalid"
  | .pin .missing _ => "missing-pin"
  | .pin (.unsupported ..) _ => "unsupported-pin"
  | .schema (.unknown ..) => "unknown-item"
  | .schema (.languageRulesVersion ..) => "language-rules-version-value"
  | .schema (.ssaWorkTicks ..) => "ssa-work-ticks-value"
  | .schema (.clauseValue ..) => "policy-clause-value"
  | .schema (.maxStackBytes ..) => "max-stack-bytes-value"

/-! ### The Lean semantics' verdict -/

/-- What Slice 1 admission gives a source program: admission, a located refusal, or a Core refusal
the admission view cannot locate (`AdmissionFailure.missingLocation`), which no case expects. -/
inductive Verdict where
  | admitted
  | refused (cause : RefusalCause)
  | unlocated (reason : Admission.Refusal)

/-- The verdict of Slice 1 admission on a source program, computed by the registered producer:
preparation (`SurfacePreparation.prepareSurface1`), then the Core checker on the prepared program,
whose refusal the admission view renders at its typed selectors (`AdmissionView.render`). -/
def owed (src : Surface1.SourceProgram) : Verdict :=
  match StageInterface.SurfacePreparation.prepareSurface1 src with
  | .error cause => .refused cause
  | .ok p =>
    match checkProgram (AdmissionView.one p).program with
    | .ok _ => .admitted
    | .error reason =>
      match (AdmissionView.one p).render reason with
      | some cause => .refused cause
      | none => .unlocated reason

/-- The producer's located refusal is the refusal admission owes, for every source program. -/
theorem owed_sound {src : Surface1.SourceProgram} {r : RefusalCause} (h : owed src = .refused r) :
    StageInterface.FirstApplicableRefusal src r := by
  unfold owed at h
  split at h
  · rename_i cause hprep
    cases h
    exact Or.inl ((ConcreteSpec.Proofs.Surface1Preparation.prepareSurface1_error_iff src .admission r).mp
      hprep)
  · rename_i p hprep
    split at h
    · cases h
    · rename_i reason hcheck
      split at h
      · rename_i cause hrender
        cases h
        exact Or.inr ⟨p, reason, hprep, (checkProgramWith_error_iff_refused .static _ reason).mp hcheck,
          (AdmissionView.render_eq_some_iff _ reason _).mp hrender⟩
      · cases h

/-- A source program the producer admits prepares to a program the Core checker admits. -/
theorem owed_admitted {src : Surface1.SourceProgram} (h : owed src = .admitted) :
    ∃ p, StageInterface.SurfacePreparation.prepareSurface1 src = .ok p ∧
      check (AdmissionView.one p).program = true := by
  unfold owed at h
  split at h
  · cases h
  · rename_i p hprep
    split at h
    · rename_i hcheck
      exact ⟨p, hprep, by simp [check, hcheck, Except.isOk, Except.toBool]⟩
    · split at h <;> cases h

/-- Whether a produced location is the expected source range: file 0, the same offsets, and the
line and column the source text gives its start (`SourceText.lineAt`, `columnAt`), which are
computed here from the bytes and not taken from the producer. -/
def sourceSpanMatches (text : SourceText) (expected : Span) (produced : FileSpan) : Bool :=
  expected.file == .source && produced.file == ⟨0⟩ && produced.startOffset == expected.start &&
    produced.endOffset == expected.stop && produced.line == text.lineAt expected.start &&
    produced.col == text.columnAt expected.start

/-- Whether a produced source refusal is the expected one. -/
def refusalMatches (text : SourceText) (expected : Expectation) (cause : RefusalCause) : Bool :=
  match expected with
  | .refused rule kind primary related =>
    cause.rule == rule.val && RefusalCause.kind cause == kind &&
      sourceSpanMatches text primary cause.primary &&
      cause.related.length == related.length &&
      (cause.related.zip related).all fun ((label, span), want) =>
        label.text == want.label && sourceSpanMatches text want.span span
  | _ => false

/-- Whether the Lean semantics gives a parsed source program the expected outcome. -/
def sourceHolds (text : SourceText) (src : Surface1.SourceProgram) (expected : Expectation) : Bool :=
  match owed src with
  | .refused cause => refusalMatches text expected cause
  | .unlocated _ => false
  | .admitted =>
    match expected, Slice1Source.run src with
    | .returns status, .done (.returned value) => value.val == status
    | .aborts call, .done (.trapped .abort span) =>
      sourceSpanMatches text call (StageInterface.surfaceFileSpan span)
    | _, _ => false

/-- The manifest decoder of slice 1's suite: the 0.1 schema at slice 1's stage. -/
def decodeManifest (manifest : String) : Except Project.Manifest.Refusal Project.Manifest.Settings :=
  Project.Manifest.decodeWith Project.Manifest.schemaV0_1Slice1 manifest

/-- Whether the manifest decoder gives a manifest the expected outcome: `some` the verdict when
the manifest decides the case (a refusal, which must be the expected one with no expected policy,
or an accepted manifest whose policy is not the expected one), `none` when the manifest is accepted with the expected
policy and the source decides the case. -/
def manifestHolds (manifest : String) (policy : Option Policy) (expected : Expectation) :
    Option Bool :=
  match decodeManifest manifest, expected with
  | .error refusal, .refused rule kind primary [] =>
    some (policy.isNone && refusal.rule == rule.val && manifestKind refusal == kind && primary.file == .manifest &&
      refusal.span.start == primary.start && refusal.span.stop == primary.stop)
  | .error _, _ => some false
  | .ok settings, _ =>
    if policy == some ⟨settings.clauses, settings.maxStackBytes⟩ then none else some false

/-- The source text of a fixture's bytes. -/
def sourceText (source : String) : SourceText := SourceText.ofBytes source.toUTF8.toList

/-- Whether a case holds, given the source program its source bytes denote (`none` if they do not
parse). A manifest refusal decides the case; otherwise its source does. -/
def Case.holds (parse : String → Option Surface1.SourceProgram) (c : Case) : Bool :=
  let source := fun () => match parse c.source with
    | some src => sourceHolds (sourceText c.source) src c.expect
    | none => false
  match c.manifest with
  | none => source ()
  | some manifest => (manifestHolds manifest c.policy c.expect).getD (source ())

/-- A source case that holds with an expected refusal is refused, by the refusal admission owes
the program its bytes denote, citing the expected rule. -/
theorem Case.holds_refused {parse : String → Option Surface1.SourceProgram} {c : Case}
    {rule : RegisteredRule} {kind : String} {primary : Span} {related : List Related}
    (h : c.holds parse = true) (hm : c.manifest = none)
    (he : c.expect = .refused rule kind primary related) :
    ∃ src r, parse c.source = some src ∧ StageInterface.FirstApplicableRefusal src r ∧
      r.rule = rule.val := by
  unfold Case.holds at h
  rw [hm] at h
  cases hp : parse c.source with
  | none => simp [hp] at h
  | some src =>
    simp only [hp] at h
    unfold sourceHolds at h
    rw [he] at h
    cases ho : owed src with
    | admitted =>
      rw [ho] at h
      simp at h
    | unlocated _ =>
      rw [ho] at h
      simp at h
    | refused cause =>
      rw [ho] at h
      simp only [refusalMatches, Bool.and_eq_true, beq_iff_eq] at h
      exact ⟨src, cause, rfl, owed_sound ho, h.1.1.1.1⟩

/-- The rule a case's expected refusal cites, if it expects one. -/
def Case.refusedRule? (c : Case) : Option RuleId :=
  match c.expect with
  | .refused rule .. => some rule.val
  | _ => none

/-- A source case that holds and expects a refusal is refused, by the refusal admission owes the
program its bytes denote, citing the case's rule. -/
theorem Case.holds_first_refusal {parse : String → Option Surface1.SourceProgram} {c : Case}
    (h : c.holds parse = true) (hm : c.manifest = none) (hr : c.refusedRule?.isSome = true) :
    ∃ src r, parse c.source = some src ∧ StageInterface.FirstApplicableRefusal src r ∧
      c.refusedRule? = some r.rule := by
  cases he : c.expect with
  | refused rule kind primary related =>
    obtain ⟨src, r, hp, hf, hrule⟩ := Case.holds_refused h hm he
    exact ⟨src, r, hp, hf, by simp [Case.refusedRule?, he, hrule]⟩
  | returns _ => simp [Case.refusedRule?, he] at hr
  | aborts _ => simp [Case.refusedRule?, he] at hr

/-! ### Exercised rules and mutations -/

/-- `ProgramPermitted@1`, which every admitted program satisfies (`check`). -/
def programPermittedRule : RuleId := ⟨``ProgramPermitted, 1⟩

/-- The rules a case exercises, fixed by the suite rather than written by hand: a refused case its
cited rule; an admitted case `ProgramPermitted@1`, `LanguagePinAccepted@1` if it has a manifest
(its pin was accepted), and the rules its one-line mutants are refused under, which the admitted
base satisfies where each mutant's edit (a replaced, inserted or erased line) breaks them. -/
def Suite.exercised (suite : Suite) (c : Case) : List RuleId :=
  match c.refusedRule? with
  | some rule => [rule]
  | none =>
    let pin := if c.manifest.isSome then [Project.languagePinRule] else []
    let mutants := (suite.cases.filter (·.base == some c.id)).filterMap Case.refusedRule?
    ([programPermittedRule] ++ pin ++ mutants).eraseDups

/-- The `\n`-separated lines of a text, by structural recursion so that `decide` evaluates it. -/
def lines : List Char → List (List Char)
  | [] => [[]]
  | '\n' :: rest => [] :: lines rest
  | c :: rest =>
    match lines rest with
    | [] => [[c]]
    | line :: more => (c :: line) :: more

/-- Whether `edited` differs from `original` in exactly one line: one line replaced, inserted or
erased. -/
def oneLineEdit (original edited : String) : Bool :=
  let a := lines original.toList
  let b := lines edited.toList
  (a.length == b.length && (a.zip b).countP (fun (x, y) => x != y) == 1) ||
    (List.range b.length).any (fun i => b.eraseIdx i == a && a.length + 1 == b.length) ||
    (List.range a.length).any (fun i => a.eraseIdx i == b && b.length + 1 == a.length)

/-- Whether a mutant is a one-line edit of its admitted base: of the source with the same
manifest, or of the manifest with the same source. -/
def Suite.mutationWellFormed (suite : Suite) (c : Case) : Bool :=
  match c.base with
  | none => true
  | some id =>
    match suite.cases.find? (·.id == id) with
    | none => false
    | some base =>
      base.refusedRule?.isNone && c.refusedRule?.isSome &&
        ((c.manifest == base.manifest && oneLineEdit base.source c.source) ||
          (c.source == base.source &&
            match base.manifest, c.manifest with
            | some m, some m' => oneLineEdit m m'
            | none, some m' => oneLineEdit "" m'
            | some m, none => oneLineEdit m ""
            | none, none => false))

/-- The locations an expectation names. -/
def Expectation.spans : Expectation → List Span
  | .returns _ => []
  | .aborts call => [call]
  | .refused _ _ primary related => primary :: related.map (·.span)

/-- A span is a range of its fixture's bytes: it starts no later than it stops, and stops within
the source, or within the manifest, which the case then has. -/
def Case.spanWithin (c : Case) (s : Span) : Bool :=
  s.start ≤ s.stop &&
    match s.file, c.manifest with
    | .source, _ => s.stop ≤ c.source.utf8ByteSize
    | .manifest, some manifest => s.stop ≤ manifest.utf8ByteSize
    | .manifest, none => false

/-- The suite's structural well-formedness: distinct ids, every mutant a one-line edit of an
admitted base, an expected policy only for a case with a manifest, and every expected location
within its fixture's bytes. -/
def Suite.wellFormed (suite : Suite) : Bool :=
  (suite.cases.map (·.id)).Nodup && suite.cases.all suite.mutationWellFormed &&
    suite.cases.all (fun c => c.manifest.isSome || c.policy.isNone) &&
    suite.cases.all fun c => c.expect.spans.all c.spanWithin

/-- The rules the suite's refused cases cite. -/
def Suite.refusedRules (suite : Suite) : List RuleId :=
  (suite.cases.filterMap Case.refusedRule?).eraseDups

/-- Rules of slice 1's registry segment no slice 1 source or manifest can exercise yet, each with
its reason. -/
def slice1Unexercisable : List (RuleId × String) :=
  [(⟨``Core.OwnershipRule.FreshBinder, 1⟩,
    "preparation gives every binder a fresh Core identity, so no slice 1 source breaks it (plan F4)"),
   (⟨``Core.OwnershipRule.FreshPattern, 1⟩,
    "preparation gives every pattern binder a fresh Core identity (plan F4)"),
   (Project.clauseRule,
    "a policy clause is judged against R-0575's per-function facts, which slice 1 does not yet derive")]

/-- The rules slice 1's suite must exercise: the slice's registry segment (`Core.slice1Rules`), in
order, without the unexercisable ones, then the manifest item rule at the revision that judges
slice 1's `[policy]` table (`Manifest.schemaItemRule`, `SchemaItemKnown@4`), which is registered
with the manifest rules rather than in the segment. -/
def slice1Required : List RuleId :=
  Core.slice1Rules.filter (fun rule => !(slice1Unexercisable.any (·.1 == rule))) ++
    [Project.Manifest.schemaItemRule]

/-- The required rules a set of executed refusal citations leaves unexercised, in order. -/
def slice1Missing (exercised : List RuleId) : List RuleId :=
  slice1Required.filter (· ∉ exercised)

end ConcreteSpec.Conformance

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Conformance.Case.base.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Conformance.Case.id.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Conformance.Case.manifest.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Conformance.decodeManifest.eq_1
