import Concrete.Driver.Refines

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

Round 1 covers the parser stage, whose refusals are fully characterized by the grammar
specification (`Derives`, `DerivesTrace`): `Slice0Rules.Parsed@1`,
`Slice0Rules.AdmittedProduction@3` and `Slice0Rules.DecimalLiteral@1`.

* `parse_refusal_sound`: every parser refusal of the driver reports a cause whose rule the
  specification forbids the input under.
* `parse_refusal_complete`: every input the specification forbids under a parser rule is refused
  by the driver, on either route and at every profile, with exactly that rule.

The lexer, surface-preparation and Core-checker stages and the resource-limit class are not yet
covered here; `docs/slice0/README.md` lists the rules covered and missing.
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

/-- The specification forbids the slice-0 source `input` under the registered rule `rule`.
Each constructor states that the earlier stages accept the input. -/
inductive Forbids (route : Route) (input : Source) : RuleId → Prop
  /-- `Slice0Rules.Parsed@1`: the token stream has no complete derivation in any slice. -/
  | malformed {stream : TokenStream} :
      input.slice = slice0 → LexedTo input stream →
      (¬ ∃ tree required steps,
        Derives grammar required grammar.start stream.parserView.tokens.toList tree steps) →
      Forbids route input ⟨``Slice0Rules.Parsed, 1⟩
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
      Forbids route input ⟨``Slice0Rules.AdmittedProduction, 3⟩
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
      Forbids route input ⟨``Slice0Rules.DecimalLiteral, 1⟩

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
  simp only [bind_eq_error, mapError_eq_error, mapError_eq_ok] at ran
  rcases ran with ⟨_, _, impossible⟩ | ⟨stream, lexed, ⟨_, parsed, same⟩ | ⟨ast, -, after⟩⟩
  · cases impossible
  · cases same
    exact ⟨stream, lexed, (parserEntry_run_eq_error_iff _ _ stream _).mp parsed⟩
  · exact absurd after (afterParse_ne_parse _ route ast refusal)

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
production run, on either route and at every profile, reports a source cause, and the
specification forbids the input under exactly that cause's rule. -/
theorem parse_refusal_sound {profile : Profile} {route : Route} {input : Source}
    {refusal : ParseRefusal} (slice : input.slice = slice0)
    (ran : run (production profile) route input = .error (.parse refusal)) :
    ∃ cause, (Failure.parse refusal).sourceCause = some cause ∧ Forbids route input cause.rule := by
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

/-- **Parser-stage refusal completeness.** Every input the specification forbids under a parser
rule is refused by the production run, on either route and at every profile, with a parser
failure whose reported cause cites exactly that rule. -/
theorem parse_refusal_complete {profile : Profile} {route : Route} {input : Source} {rule : RuleId}
    (forbidden : Forbids route input rule) :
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

/-- An input the production run accepts, on some route at some profile, is forbidden under no
rule of this module. -/
theorem not_forbids_of_ok {profile : Profile} {route : Route} {input : Source} {rule : RuleId}
    (accepted : (run (production profile) route input).isOk = true) : ¬ Forbids route input rule := by
  intro forbidden
  obtain ⟨_, _, ran, -⟩ := parse_refusal_complete (profile := profile) forbidden
  rw [ran] at accepted
  cases accepted

/-- The specification's parser-stage verdict on an input is unique: an input is forbidden under at
most one rule of this module. -/
theorem forbids_unique {route : Route} {input : Source} {rule rule' : RuleId}
    (forbidden : Forbids route input rule) (forbidden' : Forbids route input rule') : rule = rule' := by
  let profile := productionProfile .lcb .x86_64Linux productionSSAWork
  obtain ⟨_, _, ran, reported, citation⟩ := parse_refusal_complete (profile := profile) forbidden
  obtain ⟨_, _, ran', reported', citation'⟩ := parse_refusal_complete (profile := profile) forbidden'
  rw [ran] at ran'
  cases ran'
  rw [reported] at reported'
  cases reported'
  exact citation.symm.trans citation'

end Concrete.Driver.Refusals
