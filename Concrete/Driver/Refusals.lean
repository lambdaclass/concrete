import Concrete.Driver.Refines
import Concrete.Frontend.SurfaceRefusals

/-!
# Slice 0 refusals at the registered driver entry: soundness and completeness

`Driver.run_refines` covers what the production run does with a program it accepts. This module
states the other half at the same entry, `Driver.run (Driver.production profile) route input`,
over the same root as `Slice0EndToEnd.registered_refines`: the registered lexer's stream of the
input's entry file, with its lexical judgment `Lexes`.

* `Forbids route input rule` is the specification's verdict: the input is a slice-0 source and
  the judgment of the registered rule `rule` fails on it, in the stage order of the
  [refusal-precedence decision](../../docs/decisions.md#decided-2026-11-28-refusal-precedence)
  (each constructor states that every earlier stage accepts).
* `Failure.sourceCause` is the cause a driver failure reports; its rendered diagnostic cites
  exactly `cause.rule` (`Failure.diagnosticAt_iff`).

* `Verdict profile route input failure` classifies a refusal: outside the slice-0 domain;
  forbidden by the specification under exactly the reported rule; a lexical or Core-checker
  refusal transported with its stage's verdict; the scanner's digit limit (a resource limit, the
  program may be valid); or a backend stage refusing a program the front end accepts.

Theorems (every profile, both routes):

* `refusal_sound`: every refusal of the production run satisfies `Verdict`; a refusal the
  specification forbids is forbidden under exactly its reported rule. `Verdict` records the
  class, not the failing stage; that the elaborator, an internal parser step (`ParserCanStep@1`)
  and stream-coordinate validation never refuse a slice-0 source with an entry file is shown
  inside the proof, not stated.
* `refusal_complete`: every input `Forbids` names is refused, with a reported cause the
  specification forbids it under. A parser-stage violation is reported under exactly its rule
  (`parse_refusal_complete`, and `forbids_of_parse_unique`: such an input is forbidden under no
  other rule). A program with several surface violations is reported under the first in source
  order, as the precedence decision requires.
* `not_forbids_of_ok`: an accepted input is forbidden under no rule.

Rules with a specification judgment here: `Slice0Rules.Parsed@1`, `AdmittedProduction@3` and
`DecimalLiteral@1` (grammar specification, `Derives` and `DerivesTrace`); `EntryName@1`,
`NamedBinding@1`, `FreshLocal@1`, `UnreservedLocal@2`, `LocalBound@1`, `ExpectedTypeLiteral@1`,
`ReachableBody@1` and `Returns@1` (the `Slice0Rules` judgments, through
`Frontend.SurfaceRefusals.Violation`). The slice-0 grammar has no wildcard binding, so the parser
refuses one under `AdmittedProduction@3` before `NamedBinding@1` could be reported.

Not yet linked to a specification judgment (the next round's obligations):

* `Lexed@2`, including a decimal leading zero: `Verdict.lexical` carries the scanner's verdict
  (`LexRefuses`); the link to the declarative lexical relation needs scanner completeness.
* `LiteralTyped@1`, `AdditionFits@1` (checked-overflow admission), `LocalsUsed@1`, `Admitted@1`
  and the ownership fallback: `Verdict.core` carries the checker's verdict (`CoreRefuses`).
* Backend-stage refusals (`Verdict.backend`): resource limits, backend policy and validator
  incompleteness are not yet told apart.
* Manifest and project refusals occur before a `Source` exists (`Driver/Project.lean`), outside
  this entry's root.

`WithinLimit@1` is a resource class (`Verdict.digitLimit`), not a language rule. `Predictive@1`
is a property of the grammar, not of a program.
-/

namespace Concrete.Driver.Refusals

open Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-! ## The reported cause -/

/-- The source cause a driver failure reports, when it reports one. -/
def _root_.Concrete.Driver.Failure.sourceCause : Failure → Option RefusalCause
  | .lex (.source cause) => some cause
  | .parse refusal => RefusalCause.ofParseRefusal? refusal
  | .elaborate (.source cause) => some cause
  | .admission (.refused cause) => some cause
  | .stage (.admission (.refused cause)) => some cause
  | _ => none

/-- A failure with a source cause is rendered as that cause on every backend. -/
theorem _root_.Concrete.Driver.Failure.toRefusal_of_sourceCause {failure : Failure}
    {cause : RefusalCause} (reported : failure.sourceCause = some cause) (backend : BackendKind) :
    failure.toRefusal backend = .source cause := by
  cases failure with
  | lex refusal =>
    cases refusal with
    | missingFile => cases reported
    | source _ => cases reported; rfl
  | parse refusal => exact Refusal.ofParseRefusal_eq_source reported
  | elaborate refusal => cases refusal <;> cases reported <;> rfl
  | admission failure => cases failure <;> cases reported <;> rfl
  | stage failure =>
    cases failure <;> try cases reported
    rename_i failure
    cases failure <;> cases reported <;> rfl
  | pass _ => cases reported

/-- The rendered diagnostic of a failure with a source cause cites exactly that cause's rule. -/
theorem _root_.Concrete.Driver.Failure.diagnosticAt_iff {failure : Failure} {cause : RefusalCause}
    (reported : failure.sourceCause = some cause) (backend : BackendKind) (rule : RuleId) :
    ((failure.toRefusal backend).diagnosticAt rule).isSome = true ↔ rule = cause.rule := by
  rw [failure.toRefusal_of_sourceCause reported]
  exact Refusal.source_diagnosticAt_iff cause rule

/-! ## The specification's verdict -/

/-- The registered slice-0 grammar. -/
abbrev grammar : SharedGrammar (sliceGrammarCount slice0) := sliceGrammar slice0

/-- The registered lexer accepts the input's entry file with the token stream `stream`, whose
lexical meaning is `Lexes` (the root `Slice0EndToEnd.registered_refines` states). -/
def LexedTo (input : Source) (stream : TokenStream) : Prop :=
  Concrete.Lex.lexStream input = .ok stream ∧ Lexes input stream

/-- The parser stage of the specification forbids the slice-0 source `input` under the registered
rule `rule`: the lexer accepts the input and the grammar specification refuses its stream. -/
inductive ParseForbids (input : Source) : RuleId → Prop
  /-- `Slice0Rules.Parsed@1`: the token stream has no complete derivation in any slice. -/
  | malformed {stream : TokenStream} :
      input.slice = slice0 → LexedTo input stream →
      (¬ ∃ tree required steps,
        Derives grammar required grammar.start stream.parserView.tokens.toList tree steps) →
      ParseForbids input ⟨``Slice0Rules.Parsed, 1⟩
  /-- `Slice0Rules.AdmittedProduction@3`: the stream has a complete derivation, none in slice 0,
  and the first out-of-slice event of a derivation, in source order, is a production. -/
  | outsideProduction {stream : TokenStream} {required : Slice} {tree steps events}
      {hit : SliceEvent} {production : ConcreteSpec.GrammarData.ProductionId} :
      input.slice = slice0 → LexedTo input stream →
      (¬ ∃ tree steps,
        Derives grammar slice0 grammar.start stream.parserView.tokens.toList tree steps) →
      DerivesTrace grammar required (eofFileSpan input) grammar.start 0
        stream.parserView.tokens.toList [] tree steps events →
      firstOutOfSlice slice0 events = some hit → hit.cause = .production production →
      ParseForbids input ⟨``Slice0Rules.AdmittedProduction, 3⟩
  /-- `Slice0Rules.DecimalLiteral@1`: as `outsideProduction`, with a non-decimal integer
  literal as the first out-of-slice event. -/
  | nonDecimal {stream : TokenStream} {required : Slice} {tree steps events}
      {hit : SliceEvent} {radix : ConcreteSpec.Surface0.Radix} :
      input.slice = slice0 → LexedTo input stream →
      (¬ ∃ tree steps,
        Derives grammar slice0 grammar.start stream.parserView.tokens.toList tree steps) →
      DerivesTrace grammar required (eofFileSpan input) grammar.start 0
        stream.parserView.tokens.toList [] tree steps events →
      firstOutOfSlice slice0 events = some hit → hit.cause = .nonDecimal radix →
      ParseForbids input ⟨``Slice0Rules.DecimalLiteral, 1⟩

/-- The parser stage accepts the stream with a slice-0 derivation of the tree `tree`, and the
frozen decoder reads it as the surface program `program` (the root `registered_refines` states). -/
def ParsedTo (stream : TokenStream) (tree : SyntaxTree) (program : ConcreteSpec.Surface0.Program) :
    Prop :=
  (∃ steps, Derives grammar slice0 grammar.start stream.parserView.tokens.toList (.inl tree) steps) ∧
    Concrete.Elab.surfaceProgram tree = some program

/-- The specification forbids the slice-0 source `input` under the registered rule `rule`. Each
constructor states that the earlier stages accept the input. -/
inductive Forbids (route : Route) (input : Source) : RuleId → Prop
  /-- A parser rule (`ParseForbids`). -/
  | parse {rule : RuleId} : ParseForbids input rule → Forbids route input rule
  /-- A surface rule (`Frontend.SurfaceRefusals.Violation`): the parsed program violates it. -/
  | surface {stream : TokenStream} {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program}
      {rule : RuleId} :
      input.slice = slice0 → LexedTo input stream → ParsedTo stream tree program →
      Frontend.SurfaceRefusals.Violation program rule → Forbids route input rule

/-- Core checking refuses the program after surface preparation accepts it: on the checked route
the declarative `Checked` judgment fails (`CoreInput.CheckerRefuses`), on the unchecked route
static typing fails (`CoreInput.StaticRefuses`); `cause` is the checker's rendered refusal. That
the specification forbids the program under exactly `cause.rule` is the next round's obligation
(the module header lists it). -/
inductive CoreRefuses (route : Route) (input : Source) (cause : RefusalCause) : Prop
  | intro {stream : TokenStream} {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program}
      {core : CoreInput (sliceLanguage slice0)} :
      input.slice = slice0 → LexedTo input stream → ParsedTo stream tree program →
      (AdmissionInput.pending input.project (.zero program) rfl).prepare = .ok core →
      (match route with
        | .checked => core.CheckerRefuses cause
        | .unchecked => core.StaticRefuses cause) →
      CoreRefuses route input cause

/-- The front end accepts the input: on the checked route through admission (Core checking
included), on the unchecked route through static typing. -/
def FrontAccepts (profile : Profile) : Route → Source → Prop
  | .checked, input => ∃ admitted, front (production profile) input = .ok admitted
  | .unchecked, input => ∃ core, uncheckedCore (production profile) input = .ok core

/-- The classification of a refusal `failure` of the production run on `input`. -/
inductive Verdict (profile : Profile) (route : Route) (input : Source) : Failure → Prop
  /-- The input is outside the slice-0 driver's domain: its entry file is missing or it selects
  another slice. -/
  | outsideDomain {failure : Failure} :
      ¬ (Source.WF input ∧ input.slice = slice0) → Verdict profile route input failure
  /-- The specification forbids the input under exactly the reported rule. -/
  | forbidden {failure : Failure} {cause : RefusalCause} :
      failure.sourceCause = some cause → Forbids route input cause.rule →
      Verdict profile route input failure
  /-- A lexical refusal (`Slice0Rules.Lexed@2`), the scanner's own verdict (`LexRefuses`). That
  the specification's lexical relation has no derivation is the next round's obligation. -/
  | lexical {cause : RefusalCause} :
      input.slice = slice0 → LexRefuses input (.source cause) →
      cause.rule = ⟨``Slice0Rules.Lexed, 2⟩ → Verdict profile route input (.lex (.source cause))
  /-- A resource limit, not a language rule: an integer literal's digit run exceeds the
  scanner's configured limit (`Slice0Rules.WithinLimit@1`). The program may be valid. -/
  | digitLimit {limit : Nat} {span : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → LexRefuses input (.source (.lexical (.digitLimit limit) span)) →
      Verdict profile route input (.lex (.source (.lexical (.digitLimit limit) span)))
  /-- Core checking refuses the program (`CoreRefuses`). -/
  | core {failure : Failure} {cause : RefusalCause} :
      failure.sourceCause = some cause → CoreRefuses route input cause →
      Verdict profile route input failure
  /-- A backend stage refuses a program the front end accepts. Its classification (resource
  limits, backend policy, validator incompleteness) is the next round's obligation. -/
  | backend {failure : StageFailure} :
      FrontAccepts profile route input → Verdict profile route input (.stage failure)

/-! ## The production run, stage by stage -/

private theorem bind_eq_error {ε α β : Type _} {x : Except ε α} {f : α → Except ε β} {e : ε} :
    (x >>= f) = .error e ↔ x = .error e ∨ ∃ a, x = .ok a ∧ f a = .error e := by
  cases x <;> simp [bind, Except.bind]

private theorem mapError_eq_error {ε ε' α : Type _} {x : Except ε α} {g : ε → ε'} {e : ε'} :
    x.mapError g = .error e ↔ ∃ e', x = .error e' ∧ g e' = e := by
  cases x <;> simp [Except.mapError]

private theorem mapError_eq_ok {ε ε' α : Type _} {x : Except ε α} {g : ε → ε'} {a : α} :
    x.mapError g = .ok a ↔ x = .ok a := by
  cases x <;> simp [Except.mapError]

private theorem run_eq {profile : Profile} (route : Route) (input : Source) :
    run (production profile) route input =
      ((Concrete.Lex.lexStream input).mapError Failure.lex >>= fun stream =>
        ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
          Failure.parse >>= fun ast => afterParse (production profile) route ast) :=
  rfl

/-- The chain after the parser reports no parser failure. -/
private theorem afterParse_ne_parse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start))
    (refusal : ParseRefusal) : afterParse passes route ast ≠ .error (.parse refusal) := by
  unfold afterParse
  cases route <;> simp [bind_eq_error, mapError_eq_error]

/-- A parser refusal of the production run is the registered parser's refusal of the registered
lexer's stream. -/
private theorem run_parse {profile : Profile} {route : Route} {input : Source} {refusal : ParseRefusal}
    (ran : run (production profile) route input = .error (.parse refusal)) :
    ∃ stream, Concrete.Lex.lexStream input = .ok stream ∧
      ((sliceParser slice0).run stream.parserView).2 = some (.error refusal) := by
  rw [run_eq] at ran
  cases lexed : Concrete.Lex.lexStream input with
  | error _ => rw [lexed] at ran; cases ran
  | ok stream =>
    rw [lexed] at ran
    change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
      Failure.parse >>= _ = _ at ran
    cases parsed : (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream with
    | error r =>
      rw [parsed] at ran
      cases ran
      exact ⟨stream, rfl, (parserEntry_run_eq_error_iff _ _ stream _).mp parsed⟩
    | ok ast =>
      rw [parsed] at ran
      exact absurd ran (afterParse_ne_parse _ route ast refusal)

/-- The parser's refusal of the registered lexer's stream is the production run's refusal. -/
private theorem run_of_parse {profile : Profile} (route : Route) {input : Source}
    {stream : TokenStream} {refusal : ParseRefusal} (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsed : ((sliceParser slice0).run stream.parserView).2 = some (.error refusal)) :
    run (production profile) route input = .error (.parse refusal) := by
  rw [run_eq, lexed]
  change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
    Failure.parse >>= _ = _
  rw [(parserEntry_run_eq_error_iff _ _ stream _).mpr parsed]
  rfl

/-! ## Parser stage -/

/-- A slice with a derivation has a least such slice. -/
private theorem least_slice {P : Slice → Prop} {s : Slice} (holds : P s) :
    ∃ least, P least ∧ ∀ earlier : Slice, earlier.val < least.val → ¬ P earlier := by
  suffices ∀ k (s : Slice), s.val ≤ k → P s →
      ∃ least, P least ∧ ∀ earlier : Slice, earlier.val < least.val → ¬ P earlier from
    this s.val s (Nat.le_refl _) holds
  intro k
  induction k with
  | zero =>
    intro s bound holds
    exact ⟨s, holds, fun earlier lt => absurd lt (by omega)⟩
  | succ k ih =>
    intro s bound holds
    by_cases below : ∃ e : Slice, e.val ≤ k ∧ P e
    · obtain ⟨e, ebound, eholds⟩ := below
      exact ih e ebound eholds
    · refine ⟨s, holds, fun earlier lt eholds => below ⟨earlier, by omega, eholds⟩⟩

/-- **Parser-stage refusal soundness.** On a slice-0 source, every parser refusal of the
production run, on either route and at every profile, reports a source cause, and the parser
stage of the specification forbids the input under exactly that cause's rule. -/
theorem parse_refusal_sound {profile : Profile} {route : Route} {input : Source}
    {refusal : ParseRefusal} (slice : input.slice = slice0)
    (ran : run (production profile) route input = .error (.parse refusal)) :
    ∃ cause, (Failure.parse refusal).sourceCause = some cause ∧ ParseForbids input cause.rule := by
  obtain ⟨stream, lexed, parsed⟩ := run_parse ran
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have source : stream.parserView.source = input := lexes.1
  have wf : stream.parserView.WF := lexes.2.1
  have lexedTo : LexedTo input stream := ⟨lexed, lexes⟩
  cases refusal with
  | invalidStream span reason =>
    have bad := (parserEngine_invalidStream_iff (sliceParser slice0) _ span reason).mp parsed
    rw [show stream.parserView.invalidLocation = none from wf] at bad
    cases bad
  | malformed rule cause span =>
    obtain ⟨issue, reported, rule, -⟩ := RefusalCause.ofParseRefusal?_malformed rule cause span
    refine ⟨_, reported, rule ▸ ?_⟩
    exact .malformed slice lexedTo
      ((sliceParser_malformed_iff slice0 _ wf).mp ⟨_, _, _, parsed⟩)
  | unsupported rule cause span required =>
    obtain ⟨-, -, earlierNone⟩ :=
      (sliceParser_unsupported_iff slice0 _ wf required).mp ⟨_, _, _, parsed⟩
    obtain ⟨-, -, lt, ⟨tree, steps, events, trace⟩, every⟩ :=
      parserEngine_unsupported_first_witness (sliceParser slice0) _ rule cause span required parsed
    rw [source, slice] at lt
    rw [source] at every trace
    rw [slice] at every
    obtain ⟨-, -, -, -, hit, -, -, -, -, -, hitCause, first, -⟩ := every required tree steps events trace
    have none0 := earlierNone slice0 lt
    cases cause with
    | production id =>
      obtain ⟨reported, rule, -⟩ := RefusalCause.ofParseRefusal?_unsupported_production rule id span required
      exact ⟨_, reported, rule ▸ .outsideProduction slice lexedTo none0 trace first hitCause⟩
    | nonDecimal radix =>
      obtain ⟨reported, rule, -⟩ := RefusalCause.ofParseRefusal?_unsupported_nonDecimal rule radix span required
      exact ⟨_, reported, rule ▸ .nonDecimal slice lexedTo none0 trace first hitCause⟩

/-- The registered parser's unsupported refusal of a stream whose derivation's first
out-of-slice event is `hit`, from that derivation. -/
private theorem unsupported_of_trace {input : Source} {stream : TokenStream} {required : Slice}
    {tree steps events} {hit : SliceEvent} (slice : input.slice = slice0) (lexes : Lexes input stream)
    (none0 : ¬ ∃ tree steps,
      Derives grammar slice0 grammar.start stream.parserView.tokens.toList tree steps)
    (trace : DerivesTrace grammar required (eofFileSpan input) grammar.start 0
      stream.parserView.tokens.toList [] tree steps events)
    (first : firstOutOfSlice slice0 events = some hit) :
    ∃ rule span least, ((sliceParser slice0).run stream.parserView).2 =
      some (.error (.unsupported rule hit.cause span least)) := by
  have source : stream.parserView.source = input := lexes.1
  have wf : stream.parserView.WF := lexes.2.1
  obtain ⟨least, ⟨tree', steps', derives⟩, minimal⟩ :=
    least_slice (P := fun s => ∃ tree steps,
      Derives grammar s grammar.start stream.parserView.tokens.toList tree steps)
      ⟨tree, steps, derivesTrace_to_derives trace⟩
  have positive : slice0.val < least.val := by
    refine Nat.lt_of_le_of_ne (Nat.zero_le _) fun same => none0 ?_
    have : least = slice0 := by
      cases least with
      | mk n => cases n with
        | mk v _ => change 0 = v at same; subst same; rfl
    exact this ▸ ⟨tree', steps', derives⟩
  obtain ⟨rule, cause, span, parsed⟩ :=
    (sliceParser_unsupported_iff slice0 _ wf least).mpr
      ⟨by rw [source, slice]; exact positive, ⟨tree', steps', derives⟩, minimal⟩
  obtain ⟨-, -, -, -, every⟩ :=
    parserEngine_unsupported_first_witness (sliceParser slice0) _ rule cause span least parsed
  rw [source] at every
  rw [slice] at every
  obtain ⟨-, -, -, -, hit', -, -, -, -, -, hitCause, first', -⟩ := every required tree steps events trace
  rw [first] at first'
  cases first'
  exact ⟨rule, span, least, hitCause ▸ parsed⟩

/-- **Parser-stage refusal completeness.** Every input the parser stage of the specification
forbids is refused by the production run, on either route and at every profile, with a parser
failure whose reported cause cites exactly that rule. -/
theorem parse_refusal_complete {profile : Profile} {route : Route} {input : Source} {rule : RuleId}
    (forbidden : ParseForbids input rule) :
    ∃ refusal cause, run (production profile) route input = .error (.parse refusal) ∧
      (Failure.parse refusal).sourceCause = some cause ∧ cause.rule = rule := by
  cases forbidden with
  | malformed slice lexedTo none =>
    obtain ⟨lexed, lexes⟩ := lexedTo
    obtain ⟨malformedRule, cause, span, parsed⟩ :=
      (sliceParser_malformed_iff slice0 _ lexes.2.1).mpr none
    obtain ⟨issue, reported, citation, -⟩ := RefusalCause.ofParseRefusal?_malformed malformedRule cause span
    exact ⟨_, _, run_of_parse route lexed parsed, reported, citation⟩
  | outsideProduction slice lexedTo none0 trace first hitCause =>
    obtain ⟨lexed, lexes⟩ := lexedTo
    obtain ⟨unsupportedRule, span, least, parsed⟩ := unsupported_of_trace slice lexes none0 trace first
    rw [hitCause] at parsed
    obtain ⟨reported, citation, -⟩ :=
      RefusalCause.ofParseRefusal?_unsupported_production unsupportedRule _ span least
    exact ⟨_, _, run_of_parse route lexed parsed, reported, citation⟩
  | nonDecimal slice lexedTo none0 trace first hitCause =>
    obtain ⟨lexed, lexes⟩ := lexedTo
    obtain ⟨unsupportedRule, span, least, parsed⟩ := unsupported_of_trace slice lexes none0 trace first
    rw [hitCause] at parsed
    obtain ⟨reported, citation, -⟩ :=
      RefusalCause.ofParseRefusal?_unsupported_nonDecimal unsupportedRule _ span least
    exact ⟨_, _, run_of_parse route lexed parsed, reported, citation⟩

/-- The parser stage's verdict on an input is unique: it forbids the input under at most one rule. -/
theorem parse_forbids_unique {input : Source} {rule rule' : RuleId}
    (forbidden : ParseForbids input rule) (forbidden' : ParseForbids input rule') : rule = rule' := by
  let profile := productionProfile .lcb .x86_64Linux productionSSAWork
  obtain ⟨_, _, ran, reported, citation⟩ :=
    parse_refusal_complete (profile := profile) (route := .checked) forbidden
  obtain ⟨_, _, ran', reported', citation'⟩ :=
    parse_refusal_complete (profile := profile) (route := .checked) forbidden'
  rw [ran] at ran'
  cases ran'
  rw [reported] at reported'
  cases reported'
  exact citation.symm.trans citation'

/-! ## The front end after the parser -/

private theorem step {ε α β : Type _} {x : Except ε α} {g : ε → Failure} {k : α → Except Failure β}
    {f : Failure} (h : (x.mapError g >>= k) = .error f) :
    (∃ e, x = .error e ∧ f = g e) ∨ ∃ a, x = .ok a ∧ k a = .error f := by
  cases x with
  | error e => exact .inl ⟨e, rfl, (Except.error.inj h).symm⟩
  | ok a => exact .inr ⟨a, rfl, h⟩

private theorem last {ε α : Type _} {x : Except ε α} {g : ε → Failure} {f : Failure}
    (h : x.mapError g = .error f) : ∃ e, x = .error e ∧ f = g e := by
  cases x with
  | error e => exact ⟨e, rfl, (Except.error.inj h).symm⟩
  | ok _ => cases h

/-- A stream the registered lexer produces comes from an existing entry file. -/
private theorem lexed_wf {input : Source} {stream : TokenStream}
    (lexed : Concrete.Lex.lexStream input = .ok stream) : Source.WF input := by
  show (input.project.fileAt input.entryFile).isSome = true
  cases file : input.project.fileAt input.entryFile with
  | some _ => rfl
  | none =>
    have refuses : LexRefuses input (.missingFile input.entryFile) := by simp [LexRefuses, file]
    rw [(Concrete.Lex.Bridge.lexStream_refuses input _).mpr refuses] at lexed
    cases lexed

/-- The registered parser's acceptance of a slice-0 stream is a slice-0 derivation of a tree
the frozen decoder reads as a surface program. -/
private theorem parsed_program {input : Source} {stream : TokenStream}
    {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    (slice : input.slice = slice0) (lexes : Lexes input stream)
    (parsed : ((sliceParser slice0).run stream.parserView).2 = some (.ok ast)) :
    ∃ tree program, ast = ⟨input, .inl tree⟩ ∧ ParsedTo stream tree program := by
  have source : stream.parserView.source = input := lexes.1
  obtain ⟨-, astSource, tree, program, astTree, decoded, -⟩ :=
    earlyParser_slice0_decodes (sliceParser slice0) stream.parserView ast
      (by rw [source]; exact slice) parsed
  obtain ⟨-, steps, derives, -⟩ := (sliceParser_ok_iff slice0 _ ast).mp parsed
  rw [source, slice] at derives
  rw [source] at astSource
  obtain ⟨src, tr⟩ := ast
  change src = input at astSource
  change tr = .inl tree at astTree
  subst astSource astTree
  exact ⟨tree, program, rfl, ⟨steps, derives⟩, decoded⟩

/-- A slice-0 derivation of a decodable tree is the registered parser's acceptance. -/
private theorem parse_of_parsedTo {input : Source} {stream : TokenStream} {tree : SyntaxTree}
    {program : ConcreteSpec.Surface0.Program} (slice : input.slice = slice0) (lexes : Lexes input stream)
    (parsedTo : ParsedTo stream tree program) :
    (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream =
      .ok ⟨input, .inl tree⟩ := by
  have source : stream.parserView.source = input := lexes.1
  obtain ⟨⟨steps, derives⟩, -⟩ := parsedTo
  refine (parserEntry_run_eq_ok_iff _ _ stream _).mpr ?_
  have ok := (sliceParser_ok_derives_iff slice0 stream.parserView (.inl tree)).mpr
    ⟨lexes.2.1, steps, by rw [source, slice]; exact derives⟩
  rw [source] at ok
  exact ok

/-- The elaborator reads a decoded slice-0 tree as the pending surface program. -/
private theorem elaborate_program {profile : Profile} {input : Source} {tree : SyntaxTree}
    {program : ConcreteSpec.Surface0.Program} (slice : input.slice = slice0)
    (decoded : Concrete.Elab.surfaceProgram tree = some program) :
    (registry (production profile)).elaborator.run ⟨input, .inl tree⟩ =
      .ok (.pending input.project (.zero program) rfl) := by
  change Concrete.IntegratedCore.elaborate slice0 ⟨input, .inl tree⟩ = _
  rw [Concrete.IntegratedCore.elaborate_slice0_inl input tree slice, decoded]

/-- Surface preparation of a pending slice-0 program, for either purpose. -/
private theorem prepare_pending {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} (purpose : SurfacePreparation.Purpose) :
    (AdmissionInput.pending project (.zero program) rfl : AdmissionInput (sliceLanguage slice0)).prepare
        purpose =
      match SurfacePreparation.prepareSurface0 program .admission with
      | .error issue => .error issue
      | .ok body => .ok (CoreInput.mk project slice0 (.straightLine (.zero body) rfl)) := by
  change (match SurfacePreparation.prepareSurface0 program purpose with
    | .error issue => Except.error issue
    | .ok body => .ok (CoreInput.mk project slice0 (.straightLine (.zero body) rfl))) = _
  rw [SurfacePreparation.prepareSurface0_purpose_indep program purpose .admission]
  rfl

/-- The production run's entry invariants up to the elaborator's output, on a slice-0 source the
lexer and parser accept. -/
private theorem pending_ready {profile : Profile} {input : Source} {stream : TokenStream}
    {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program} (slice : input.slice = slice0)
    (lexed : Concrete.Lex.lexStream input = .ok stream) (parsedTo : ParsedTo stream tree program) :
    (AdmissionInput.pending input.project (.zero program) rfl : AdmissionInput (sliceLanguage slice0)).Ready
      slice0 := by
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have streamWF := ((Frontend.Validate.lexer_validated (production profile) rfl).1 input stream
    ⟨lexed_wf lexed, slice⟩ lexed).1
  have astWF := ((Frontend.Validate.parser_validated (production profile)).1 stream _ streamWF
    (parse_of_parsedTo slice lexes parsedTo)).1
  exact ((Frontend.Validate.elaborator_validated (production profile) rfl).1 _ _ astWF
    (elaborate_program slice parsedTo.2)).1

/-- The chain from a route's Core-to-MIR lowering to the emitter reports only backend-stage
failures: the production bundle registers no intra-IR pass. -/
private theorem lowered_stage {profile : Profile}
    {lowered : Except StageFailure (MIR (sliceLoweringLanguage slice0) profile)} {f : Failure}
    (h : (do
      let r := registry (production profile)
      let mir ← lowered.mapError Failure.stage
      let mir ← (r.mirPasses.run mir).mapError .pass
      let memory ← (r.lowerMemory.run mir).mapError .stage
      let memory ← (r.memoryPasses.run memory).mapError .pass
      let ssa ← (r.buildSSA.run memory).mapError .stage
      let ssa ← (r.ssaPasses.run ssa).mapError .pass
      let bir ← (r.buildBIR.run ssa).mapError .stage
      let bir ← (r.birPasses.run bir).mapError .pass
      (r.emit.run bir).mapError .stage : Except Failure (BackendOutput profile)) = .error f) :
    ∃ failure, f = .stage failure := by
  rcases step h with ⟨e, -, rfl⟩ | ⟨_, -, h⟩
  · exact ⟨e, rfl⟩
  rcases step h with ⟨_, impossible, -⟩ | ⟨_, -, h⟩
  · nomatch impossible
  rcases step h with ⟨e, -, rfl⟩ | ⟨_, -, h⟩
  · exact ⟨e, rfl⟩
  rcases step h with ⟨_, impossible, -⟩ | ⟨_, -, h⟩
  · nomatch impossible
  rcases step h with ⟨e, -, rfl⟩ | ⟨_, -, h⟩
  · exact ⟨e, rfl⟩
  rcases step h with ⟨_, impossible, -⟩ | ⟨_, -, h⟩
  · nomatch impossible
  rcases step h with ⟨e, -, rfl⟩ | ⟨_, -, h⟩
  · exact ⟨e, rfl⟩
  rcases step h with ⟨_, impossible, -⟩ | ⟨_, -, h⟩
  · nomatch impossible
  obtain ⟨e, -, rfl⟩ := last h
  exact ⟨e, rfl⟩

private theorem mapError_ok {ε ε' α : Type _} {a : α} {g : ε → ε'} :
    (Except.ok a : Except ε α).mapError g = .ok a := rfl

private theorem ok_bind {ε α β : Type _} {a : α} {k : α → Except ε β} :
    (Except.ok a >>= k) = k a := rfl

/-- A lexer refusal of a slice-0 source with an entry file is a lexical cause of the scanner. -/
private theorem lex_verdict {profile : Profile} {route : Route} {input : Source} {r : LexRefusal}
    (wf : Source.WF input) (slice : input.slice = slice0)
    (refused : Concrete.Lex.lexStream input = .error r) : Verdict profile route input (.lex r) := by
  have refuses := (Concrete.Lex.Bridge.lexStream_refuses input r).mp refused
  have present : ∃ file, input.project.fileAt input.entryFile = some file := by
    change (input.project.fileAt input.entryFile).isSome = true at wf
    cases file : input.project.fileAt input.entryFile with
    | none => rw [file] at wf; cases wf
    | some found => exact ⟨found, rfl⟩
  obtain ⟨file, present⟩ := present
  cases r with
  | missingFile _ =>
    unfold LexRefuses at refuses
    rw [present] at refuses
    exact (refuses : False).elim
  | source cause =>
    have scanner : Concrete.Lex.scannerFailure (.source cause) := by
      unfold LexRefuses at refuses
      rw [present] at refuses
      exact Concrete.Lex.lexLossless_failure refuses
    cases cause with
    | lexical issue span =>
      cases issue with
      | digitLimit limit => exact .digitLimit slice refuses
      | encoding | integer | string | byte | character | comment => exact .lexical slice refuses rfl
    | parser | surface | core => exact (scanner : False).elim

/-- The checked route's admission refusal of a prepared slice-0 program. -/
private theorem admission_verdict {profile : Profile} {input : Source} {stream : TokenStream}
    {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program} {e : AdmissionFailure}
    (slice : input.slice = slice0) (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsedTo : ParsedTo stream tree program)
    (refused : (registry (production profile)).admission.run (.pending input.project (.zero program) rfl) =
      .error e) :
    Verdict profile .checked input (.admission e) := by
  have lexedTo : LexedTo input stream := ⟨lexed, Concrete.Lex.Bridge.lexStream_lexes lexed⟩
  have clause := (IntegratedCore.admission_validated (production profile) rfl).2 _ e
    (pending_ready (profile := profile) slice lexed parsedTo) refused
  cases e with
  | refused cause =>
    have refuses : AdmissionInput.CheckerRefuses _ cause := clause.2
    unfold AdmissionInput.CheckerRefuses at refuses
    rw [prepare_pending] at refuses
    cases prepared : SurfacePreparation.prepareSurface0 program .admission with
    | error canonical =>
      rw [prepared] at refuses
      change cause = canonical at refuses
      subst refuses
      exact .forbidden rfl (.surface slice lexedTo parsedTo
        (Frontend.SurfaceRefusals.prepare_sound program .admission prepared))
    | ok body =>
      rw [prepared] at refuses
      refine .core rfl (.intro slice lexedTo parsedTo ?_ refuses)
      rw [prepare_pending, prepared]
  | fragment reason =>
    cases reason with
    | sliceMismatch expected actual => exact (clause.2.2 (clause.2.1.trans clause.1.symm)).elim
    | _ => exact (clause : False).elim
  | missingLocation | unmappedEvidence => exact (clause : False).elim

/-- **Refusal soundness at the driver entry.** Every refusal of the production run, on either
route and at every profile, is classified by `Verdict`: the input is outside the slice-0 domain;
the specification forbids it under exactly the reported rule (parser and surface rules); it is a
lexical or Core-checker refusal (transported, with the stage's own verdict); it exceeds the
scanner's digit limit (a resource limit); or a backend stage refuses a program the front end
accepts. No other front-end failure occurs. -/
theorem refusal_sound {profile : Profile} {route : Route} {input : Source} {f : Failure}
    (ran : run (production profile) route input = .error f) : Verdict profile route input f := by
  by_cases domain : Source.WF input ∧ input.slice = slice0
  case neg => exact .outsideDomain domain
  obtain ⟨wf, slice⟩ := domain
  have original := ran
  rw [run_eq] at ran
  rcases step ran with ⟨r, lexFail, rfl⟩ | ⟨stream, lexed, ran⟩
  · exact lex_verdict wf slice lexFail
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have lexedTo : LexedTo input stream := ⟨lexed, lexes⟩
  rcases step ran with ⟨r, parseFail, rfl⟩ | ⟨ast, parsed, ran⟩
  · obtain ⟨cause, reported, forbidden⟩ := parse_refusal_sound slice original
    exact .forbidden reported (.parse forbidden)
  obtain ⟨tree, program, rfl, parsedTo⟩ :=
    parsed_program slice lexes ((parserEntry_run_eq_ok_iff _ _ stream _).mp parsed)
  have ready := pending_ready (profile := profile) slice lexed parsedTo
  have elaborated := elaborate_program (profile := profile) (input := input) slice parsedTo.2
  cases route with
  | checked =>
    rw [run_checked] at original
    rcases bind_eq_error.mp original with frontFail | ⟨admitted, frontRan, after⟩
    · simp only [front] at frontFail
      change (Concrete.Lex.lexStream input).mapError Failure.lex >>= _ = _ at frontFail
      rw [lexed] at frontFail
      change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
        Failure.parse >>= _ = _ at frontFail
      rw [parsed] at frontFail
      simp only [mapError_ok, ok_bind, elaborated] at frontFail
      obtain ⟨e, admissionFail, rfl⟩ := last frontFail
      exact admission_verdict slice lexed parsedTo admissionFail
    · unfold afterAdmission at after
      obtain ⟨failure, rfl⟩ := lowered_stage after
      exact .backend ⟨admitted, frontRan⟩
  | unchecked =>
    simp only [afterParse] at ran
    rcases step ran with ⟨e, elabFail, rfl⟩ | ⟨pending, elabRan, ran⟩
    · rw [elaborated] at elabFail; cases elabFail
    rw [elaborated] at elabRan
    cases elabRan
    rcases step ran with ⟨e, eligFail, rfl⟩ | ⟨prepared, eligRan, ran⟩
    · obtain ⟨cause, prepFail, rfl⟩ : ∃ cause, (AdmissionInput.pending input.project (.zero program) rfl :
          AdmissionInput (sliceLanguage slice0)).prepare .eligibility = .error cause ∧
          e = .admission (.refused cause) :=
        (eligibilityEntry_validated (sliceLanguage slice0) slice0).2 _ e ready eligFail
      rw [prepare_pending] at prepFail
      cases prepared : SurfacePreparation.prepareSurface0 program .admission with
      | ok body => rw [prepared] at prepFail; cases prepFail
      | error canonical =>
        rw [prepared] at prepFail
        cases prepFail
        exact .forbidden rfl (.surface slice lexedTo parsedTo
          (Frontend.SurfaceRefusals.prepare_sound program .admission prepared))
    have eligible := (eligibilityEntry_validated (sliceLanguage slice0) slice0).1 _ _ ready eligRan
    rcases step ran with ⟨e, typeFail, rfl⟩ | ⟨core, typed, ran⟩
    · have clause := (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0).2 _ e
        eligible.1 typeFail
      have sliceEq : prepared.slice = slice0 := eligible.1.1
      change if prepared.slice = slice0 then ∃ cause, prepared.checkStatic = .error (.refused cause) ∧
        prepared.StaticRefuses cause ∧ e = .admission (.refused cause)
        else e = .invalidInput ⟨``CoreInput.slice, 1⟩ at clause
      split at clause
      case isFalse differ => exact (differ sliceEq).elim
      obtain ⟨cause, -, refuses, rfl⟩ := clause
      have prep : (AdmissionInput.pending input.project (.zero program) rfl :
          AdmissionInput (sliceLanguage slice0)).prepare .admission = .ok prepared := by
        rw [prepare_pending]
        have := eligible.2.2
        rw [prepare_pending] at this
        exact this
      exact .core rfl (.intro slice lexedTo parsedTo prep refuses)
    obtain ⟨failure, rfl⟩ := lowered_stage ran
    refine .backend ⟨core, ?_⟩
    simp only [uncheckedCore]
    change (Concrete.Lex.lexStream input).mapError Failure.lex >>= _ = _
    rw [lexed]
    change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
      Failure.parse >>= _ = _
    rw [parsed]
    simp only [mapError_ok, ok_bind, elaborated, eligRan, typed]

/-- The registered admission refuses a pending program surface preparation refuses, with
preparation's cause: read off the stage contract. -/
private theorem admission_refuses {profile : Profile} {input : Source} {stream : TokenStream}
    {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program} {cause : RefusalCause}
    (slice : input.slice = slice0) (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsedTo : ParsedTo stream tree program)
    (prepared : SurfacePreparation.prepareSurface0 program .admission = .error cause) :
    (registry (production profile)).admission.run (.pending input.project (.zero program) rfl) =
      .error (.refused cause) := by
  have ready := pending_ready (profile := profile) slice lexed parsedTo
  have validated := IntegratedCore.admission_validated (production profile) rfl
  cases ran : (registry (production profile)).admission.run (.pending input.project (.zero program) rfl) with
  | ok admitted =>
    obtain ⟨-, core, prep, -⟩ := (validated.1 _ admitted ready ran).2
    rw [prepare_pending, prepared] at prep
    cases prep
  | error e =>
    have clause := validated.2 _ e ready ran
    cases e with
    | refused reported =>
      have refuses : AdmissionInput.CheckerRefuses _ reported := clause.2
      unfold AdmissionInput.CheckerRefuses at refuses
      rw [prepare_pending, prepared] at refuses
      change reported = cause at refuses
      rw [refuses]
    | fragment reason =>
      cases reason with
      | sliceMismatch expected actual => exact (clause.2.2 (clause.2.1.trans clause.1.symm)).elim
      | _ => exact (clause : False).elim
    | missingLocation | unmappedEvidence => exact (clause : False).elim

/-- The registered eligibility gate refuses a pending program surface preparation refuses, with
preparation's cause: read off the stage contract. -/
private theorem eligibility_refuses {profile : Profile} {input : Source} {stream : TokenStream}
    {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program} {cause : RefusalCause}
    (slice : input.slice = slice0) (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsedTo : ParsedTo stream tree program)
    (prepared : SurfacePreparation.prepareSurface0 program .admission = .error cause) :
    (registry (production profile)).eligibility.run (.pending input.project (.zero program) rfl) =
      .error (.admission (.refused cause)) := by
  have ready := pending_ready (profile := profile) slice lexed parsedTo
  have validated := eligibilityEntry_validated (sliceLanguage slice0) slice0
  cases ran : (registry (production profile)).eligibility.run (.pending input.project (.zero program) rfl) with
  | ok core =>
    have prep := (validated.1 _ core ready ran).2.2
    rw [prepare_pending, prepared] at prep
    cases prep
  | error e =>
    obtain ⟨reported, prep, rfl⟩ : ∃ reported, (AdmissionInput.pending input.project (.zero program) rfl :
        AdmissionInput (sliceLanguage slice0)).prepare .eligibility = .error reported ∧
        e = .admission (.refused reported) := validated.2 _ e ready ran
    rw [prepare_pending, prepared] at prep
    cases prep
    rfl

/-- **Refusal completeness at the driver entry.** Every source the specification forbids is
refused by the production run, on either route and at every profile, with a source cause whose
rule the specification also forbids. A parser-stage violation is reported under exactly its
rule (`parse_refusal_complete`); a surface-stage program with several violations is reported
under its earliest one (the refusal-precedence decision), which the specification forbids too. -/
theorem refusal_complete {profile : Profile} {route : Route} {input : Source} {rule : RuleId}
    (forbidden : Forbids route input rule) :
    ∃ f cause, run (production profile) route input = .error f ∧ f.sourceCause = some cause ∧
      Forbids route input cause.rule := by
  cases forbidden with
  | parse parseForbidden =>
    obtain ⟨refusal, cause, ran, reported, sameRule⟩ :=
      parse_refusal_complete (profile := profile) (route := route) parseForbidden
    exact ⟨.parse refusal, cause, ran, reported, sameRule ▸ .parse parseForbidden⟩
  | @surface stream tree program _ slice lexedTo parsedTo violation =>
    obtain ⟨lexed, lexes⟩ := lexedTo
    obtain ⟨cause, prepared⟩ := Frontend.SurfaceRefusals.prepare_complete violation .admission
    have spec : Forbids route input cause.rule := .surface slice ⟨lexed, lexes⟩ parsedTo
      (Frontend.SurfaceRefusals.prepare_sound _ .admission prepared)
    have parsed := parse_of_parsedTo slice lexes parsedTo
    have elaborated := elaborate_program (profile := profile) (input := input) slice parsedTo.2
    cases route with
    | checked =>
      refine ⟨.admission (.refused cause), cause, ?_, rfl, spec⟩
      have admitted := admission_refuses (profile := profile) slice lexed parsedTo prepared
      have frontRefused : front (production profile) input = .error (.admission (.refused cause)) := by
        simp only [front]
        change (Concrete.Lex.lexStream input).mapError Failure.lex >>= _ = _
        rw [lexed]
        change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
          Failure.parse >>= _ = _
        rw [parsed]
        simp only [mapError_ok, ok_bind, elaborated, admitted]
        rfl
      rw [run_checked, frontRefused]
      rfl
    | unchecked =>
      refine ⟨.stage (.admission (.refused cause)), cause, ?_, rfl, spec⟩
      have eligible := eligibility_refuses (profile := profile) slice lexed parsedTo prepared
      rw [run_eq, lexed]
      change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
        Failure.parse >>= _ = _
      rw [parsed]
      simp only [mapError_ok, ok_bind, afterParse, elaborated, eligible]
      rfl

/-- A source the production run accepts on a route is forbidden under no rule there. -/
theorem not_forbids_of_ok {profile : Profile} {route : Route} {input : Source}
    {output : BackendOutput profile} (ran : run (production profile) route input = .ok output)
    {rule : RuleId} : ¬Forbids route input rule := fun forbidden => by
  obtain ⟨f, -, refused, -⟩ := refusal_complete (profile := profile) forbidden
  rw [ran] at refused
  cases refused

/-- A source the parser stage of the specification forbids is forbidden under that rule alone:
a surface rule presupposes the parser's acceptance. -/
theorem forbids_of_parse_unique {route : Route} {input : Source} {rule rule' : RuleId}
    (forbidden : ParseForbids input rule) (forbidden' : Forbids route input rule') : rule' = rule := by
  cases forbidden' with
  | parse parseForbidden => exact parse_forbids_unique parseForbidden forbidden
  | @surface stream tree program _ slice lexedTo parsedTo _ =>
    obtain ⟨refusal, -, ran, -⟩ := parse_refusal_complete
      (profile := productionProfile .lcb .x86_64Linux productionSSAWork) (route := route) forbidden
    obtain ⟨stream', lexed', refused⟩ := run_parse ran
    rw [lexedTo.1] at lexed'
    cases lexed'
    have accepted := (parserEntry_run_eq_ok_iff _ _ stream _).mp (parse_of_parsedTo slice lexedTo.2 parsedTo)
    rw [accepted] at refused
    cases refused

/-- Surface preparation's verdict on the program the registered front end reads from a parse
tree; `none` off the surface form. -/
def preparedTree (ast : Parsed (grammar.value grammar.start)) :
    Option (Except RefusalCause EarlyProgram) :=
  match ast.tree with
  | .inl tree => (Concrete.Elab.surfaceProgram tree).map (SurfacePreparation.prepareSurface0 · .admission)
  | .inr _ => none

/-- When surface preparation refuses the program the registered lexer and parser read from a
slice-0 source, the specification forbids the source under the refusal's rule. -/
theorem surface_forbids {route : Route} {input : Source} {stream : TokenStream}
    {ast : Parsed (grammar.value grammar.start)} {cause : RefusalCause} (slice : input.slice = slice0)
    (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsed : (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream = .ok ast)
    (prepared : preparedTree ast = some (.error cause)) : Forbids route input cause.rule := by
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  obtain ⟨tree, program, rfl, parsedTo⟩ :=
    parsed_program slice lexes ((parserEntry_run_eq_ok_iff _ _ stream _).mp parsed)
  have decoded := parsedTo.2
  change (Concrete.Elab.surfaceProgram tree).map (SurfacePreparation.prepareSurface0 · .admission) =
    some (.error cause) at prepared
  rw [decoded] at prepared
  change some (SurfacePreparation.prepareSurface0 program .admission) = _ at prepared
  cases prepared' : SurfacePreparation.prepareSurface0 program .admission with
  | ok _ => rw [prepared'] at prepared; cases prepared
  | error reported =>
    rw [prepared'] at prepared
    cases prepared
    exact .surface slice ⟨lexed, lexes⟩ parsedTo
      (Frontend.SurfaceRefusals.prepare_sound program .admission prepared')

end Concrete.Driver.Refusals
