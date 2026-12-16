import Concrete.Driver.Refines
import Concrete.Frontend.SurfaceRefusals
import Concrete.Frontend.CoreRefusals
import Concrete.Frontend.GrammarTransport
import Concrete.Parse

/-!
# Slice 0 refusals at the registered driver entry: soundness and completeness

`Driver.run_refines` covers what the production run does with a program it accepts. This module
states the other half at the same entry, `Driver.run (Driver.production profile) route input`.

* `Forbids route input rule` is the specification's verdict: the input is a slice-0 source and
  the judgment of the registered rule `rule` fails on it, in the stage order of the
  [refusal-precedence decision](../../docs/decisions.md#decided-2026-11-28-refusal-precedence)
  (each constructor states that every earlier stage accepts). It is stated over specification
  relations only: the lexical relation `Surface0.Lexes` of the entry file's bytes (`LexesTo`,
  `Slice0Rules.Lexed@2`), the shared recognition grammar (`Derives`, `DerivesTrace`) over tokens
  whose lexical projection is that relation's token list, the payload-level slice-0 grammar
  `Surface0.Derives` (`Slice0Rules.Parsed@1`), the `Slice0Rules` judgments, surface
  preparation's translation to A-normal form (`SurfacePreparation.prepareSurface0`), and the
  declarative Core typing judgment `StmtOkWith` (`Frontend.CoreRefusals.CoreFirst`). Neither the
  registered lexer, the frozen decoder nor the Core checker appears in it.
* `ForbidsAt rulings route input rule location` is the same verdict with the location of the
  violation (`ForbidsAt.forbids`). Its parameter `rulings : OpenLocations` is where the decided
  record leaves the location open; `reportedLocations` is what the compiler reports there today.
* `Failure.sourceCause` is the cause a driver failure reports; its rendered diagnostic cites
  exactly `cause.rule` (`Failure.diagnosticAt_iff`).
* `Verdict profile route input failure` classifies a refusal:
  * outside the slice-0 domain (the entry file is missing or the input selects another slice);
  * forbidden by the specification under exactly the reported rule, at exactly the reported
    primary span (`ForbidsAt reportedLocations`);
  * the scanner's digit limit (a resource limit, the program may be valid), with the measured
    digit run that `Slice0Rules.WithinLimit@1` refuses, the literal valid through its first digit
    past the limit, and that digit's span as the reported span (`DigitLimitMeasured`);
  * a backend stage refusing a program the front end accepts, with a failure that reports no
    source cause, in the resource, policy or validator class (`backendClass`, by the failure's
    form).

Theorems (every profile, both routes):

* `refusal_sound`: every refusal of the production run satisfies `Verdict`. For an input in the
  slice-0 domain, every lexical refusal other than the digit limit, and every parser, surface and
  Core-checker refusal, is forbidden by the specification under exactly its reported rule, at its
  reported primary span: no other class covers its form. `Verdict` records the class, not the
  failing stage; that the elaborator, an internal parser step (`ParserCanStep@1`) and
  stream-coordinate validation never refuse a slice-0 source with an entry file is shown inside
  the proof, not stated.
* `forbids_unique`: on a fixed route, the specification forbids an input under at most one rule
  (at most one rule per route; the two routes can differ). Stage order fixes the stage.
  Within the parser stage the first out-of-slice event of the derivation fixes the rule
  (`parse_forbids_unique`); within the surface stage, the rule of the first violation in source
  order (`Frontend.SurfaceRefusals.FirstViolation`); within the Core stage, the first
  statement in source order without a typing derivation, then the return
  (`Frontend.CoreRefusals.CoreFirst`).
* `refusal_complete`: every input `Forbids` names under `rule` is refused with a reported cause
  whose rule is exactly `rule`, or the run stops first at the scanner's digit limit
  (`DigitLimited`). The resource refusal precedes every later stage and can preempt any rule.
* `forbidsAt_unique`: a verdict located as the compiler reports it has one location. With
  `refusal_sound`, the reported span is the only one the verdict admits.
* `ForbidsAt.ruled`: what a ruling on F1 and F3 (below) must admit for the reported spans to be
  the decided ones.
* `unsupported_refusal_primary`: for `AdmittedProduction@3` and `DecimalLiteral@1` the reported
  cause's primary span is exactly the span of the derivation's first out-of-slice event.
* `not_forbids_of_ok`: an accepted input is forbidden under no rule.

`refusal_complete` states the reported rule only; that the run's span is also the verdict's is
`refusal_sound` applied to the same run. The digit-limit measurement may hold at several literals
past the limit; that the scanner reports the first is not stated.

## Findings: locations the decided record does not fix

The precedence decision asks for the earliest primary occurrence within the stage. It does not say
which occurrence is primary for these rules, and no other decision was found that does. The
compiler is not changed and nothing is ruled here.

* `LocalsUsed@1` (finding F1 of `ConcreteChecks/IndependentSpec/Compare.lean`): is the primary span
  the `return`, where the obligation fails, or the unused binder? Reported: the `return`.
* `Lexed@2` (finding F3): for an unfinished or forbidden unit, is the primary span inside the unit,
  where it stops being one, or at the unit's first byte? Reported: `Concrete.Lex.LexicalStop`, the
  byte or byte-order mark at the first source failure, or the scalars at which reading the first
  unreadable unit stops (`Concrete.Lex.UnitStop`, one case per kind of unit).
* `EntryName@1`: is it the function's name, or the whole function? Reported: the name.
* `FreshLocal@1`: is it the second binder's name, the whole second binding, or the first binder?
  Reported: the second binder's name.
* `ExpectedTypeLiteral@1`: is it the suffixed literal, or its suffix? Reported: the literal.
* `LiteralTyped@1`: is it the literal operand, or the binding whose type it does not fit? Reported:
  the operand.

F1 and F3 await an owner ruling, so `ForbidsAt` takes the ruling as a parameter. For the other four
`Frontend.SurfaceRefusals.FirstViolation` and `Frontend.CoreRefusals.CoreFirst` state the reported
location; a different ruling changes those definitions and the compiler.

`AdditionFits@1` is located at the addition's span as surface preparation records it
(`Frontend.CoreRefusals.occurrenceSpan`). Which characters those are is shown by the controls in
`ConcreteChecks/StageInterfaces/RefusalSpec.lean`, not by a theorem.

Rules with a specification judgment here:

* `Slice0Rules.Lexed@2`, including a decimal leading zero: the entry file has no
  `Surface0.Lexes` derivation (scanner completeness, `Concrete.Lex.lexLossless_complete`).
* `Parsed@1`: no derivation in any slice.
* `AdmittedProduction@3` and `DecimalLiteral@1`: the first out-of-slice event of a derivation
  cites a production `GrammarData.AdmittedAt 0` refuses, or a radix `Slice0Rules.DecimalLiteral`
  refuses. `trace_outOfSlice_refused` shows that every such event does, so the rule judgment is a
  consequence of the trace (`firstOutOfSlice_refused`), not a premise of `ParseForbids`.
* `EntryName@1`, `FreshLocal@1`, `UnreservedLocal@2`, `LocalBound@1`, `ExpectedTypeLiteral@1`,
  `ReachableBody@1` and `Returns@1`, through `Frontend.SurfaceRefusals.FirstViolation`.
* `LiteralTyped@1`, `AdditionFits@1` (the checked route's static arithmetic policy) and
  `LocalsUsed@1`, through `Frontend.CoreRefusals.CoreFirst` over the program surface preparation
  produces.
  * Every checker refusal of such a program renders under the rule `CoreFirst` selects
    (`Frontend.CoreRefusals.check_first`, `rendered_first`).
  * Every rule it selects is refused (`check_complete`).
  * It selects only these three rules (`CoreFirst.rule_cases`), so the checker reports no
    ownership rule on slice 0.
  * `Admitted@1` is their conjunction on the checked route: `CoreFirst` selects a rule exactly
    when `Slice0Rules.Admitted` fails (`coreFirst_iff_not_admitted`). It is never itself the
    reported rule.

`NamedBinding@1` has a `FirstViolation` case, but no slice-0 derivation decodes a binding named
`_`: the slice-0 grammar has no wildcard binding, and the parser refuses one under
`AdmittedProduction@3`. The case is therefore vacuous and is not counted as covered; that no
parsed program reaches it is not proved here.

Outside this entry: manifest and project refusals occur before a `Source` exists
(`Driver/Project.lean`; `Driver.ManifestRefusals.decodeManifest_refused` locates the manifest
ones), and `concrete build` refuses a lexed source with more than `Driver.tokenLimit` tokens or whose
delimiters nest past `Driver.nestingLimit` before running this entry (`Driver.sourceLimitRefusal`,
a second `WithinLimit@1` resource refusal; `Driver/SourceLimits.lean`). These theorems say nothing
about it.

`WithinLimit@1` is a resource class (`Verdict.digitLimit`, `DigitLimited`), not a language rule.
`Predictive@1` is a property of the grammar, not of a program.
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

/-- The specification's lexical stage: the entry file of `input` derives the token list `toks`
under the lexical relation `Surface0.Lexes`, with spans in the entry file. `Slice0Rules.Lexed@2`
names the same relation with spans in file 0; `Concrete.Lex.lexes_relabel` moves a derivation
between files, and `Concrete.Lex.lexes_unique` makes the token list unique. -/
def LexesTo (input : Source) (toks : List ConcreteSpec.Surface0.Token) : Prop :=
  ∃ file, input.project.fileAt input.entryFile = some file ∧
    ConcreteSpec.Surface0.Lexes ⟨file.source.toBytes.toArray⟩ toks input.entryFile

/-- The parser stage of the specification forbids the slice-0 source `input` under the registered
rule `rule`. The recognition grammar reads tokens `toks` whose lexical projection
(`toSurface0Token`) is the lexical stage's token list; it reads nothing else of them
(`Frontend.GrammarTransport`). -/
inductive ParseForbids (input : Source) : RuleId → Prop
  /-- `Slice0Rules.Parsed@1`: the token stream has no complete derivation in any slice. -/
  | malformed {toks : List SurfaceToken} :
      input.slice = slice0 → LexesTo input (toks.map toSurface0Token) →
      (¬ ∃ tree required steps, Derives grammar required grammar.start toks tree steps) →
      ParseForbids input ⟨``Slice0Rules.Parsed, 1⟩
  /-- `Slice0Rules.AdmittedProduction@3`: the stream has a complete derivation whose first
  out-of-slice event, in source order, cites a production. `Slice0Rules.AdmittedProduction`
  (`GrammarData.AdmittedAt 0`) refuses that production (`firstOutOfSlice_refused`, from the
  trace), and the stream has no slice-0 derivation (`no_slice0_of_trace`). -/
  | outsideProduction {toks : List SurfaceToken} {required : Slice} {tree steps events}
      {hit : SliceEvent} {production : ConcreteSpec.GrammarData.ProductionId} :
      input.slice = slice0 → LexesTo input (toks.map toSurface0Token) →
      DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks [] tree steps events →
      firstOutOfSlice slice0 events = some hit → hit.cause = .production production →
      ParseForbids input ⟨``Slice0Rules.AdmittedProduction, 3⟩
  /-- `Slice0Rules.DecimalLiteral@1`: as `outsideProduction`, with the first out-of-slice event
  citing an integer radix, which `Slice0Rules.DecimalLiteral` refuses
  (`firstOutOfSlice_refused`). -/
  | nonDecimal {toks : List SurfaceToken} {required : Slice} {tree steps events}
      {hit : SliceEvent} {radix : ConcreteSpec.Surface0.Radix} :
      input.slice = slice0 → LexesTo input (toks.map toSurface0Token) →
      DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks [] tree steps events →
      firstOutOfSlice slice0 events = some hit → hit.cause = .nonDecimal radix →
      ParseForbids input ⟨``Slice0Rules.DecimalLiteral, 1⟩

/-- The arithmetic policy of a route's Core check: the checked route admits the program
(`checkProgram`, the static policy, which requires proof that an addition fits); the unchecked
route types it with runtime-checked arithmetic (`checkProgramWith .runtime`). -/
def routePolicy : Route → ConcreteSpec.ArithmeticPolicy
  | .checked => .static
  | .unchecked => .runtime

/-- The specification forbids the slice-0 source `input` under the registered rule `rule`. Each
constructor states that the earlier stages accept the input. -/
inductive Forbids (route : Route) (input : Source) : RuleId → Prop
  /-- `Slice0Rules.Lexed@2`: the entry file has no lexical derivation. -/
  | lexical {file : ConcreteSpec.Core.SourcePathSpan.File} :
      input.slice = slice0 → input.project.fileAt input.entryFile = some file →
      (¬ ∃ toks, Slice0Rules.Lexed (file.source.toBytes, toks)) →
      Forbids route input ⟨``Slice0Rules.Lexed, 2⟩
  /-- A parser rule (`ParseForbids`). -/
  | parse {rule : RuleId} : ParseForbids input rule → Forbids route input rule
  /-- A surface rule: it is the first violation in source order
  (`Frontend.SurfaceRefusals.FirstViolation`) of the program the token list derives
  (`Slice0Rules.Parsed@1`, the payload-level slice-0 grammar `Surface0.Derives`). -/
  | surface {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
      {rule : RuleId} {location : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → LexesTo input toks → Slice0Rules.Parsed (toks, program) →
      Frontend.SurfaceRefusals.FirstViolation program rule location → Forbids route input rule
  /-- A Core rule: surface preparation (`SurfacePreparation.prepareSurface0`, the specification's
  translation to A-normal form) accepts the program, and `Frontend.CoreRefusals.CoreFirst`
  selects `rule` under the route's arithmetic policy (`routePolicy`): the first statement in
  source order without a `StmtOkWith` derivation, refused under `LiteralTyped@1` (a literal it
  reads) or `AdditionFits@1` (a static addition of known operands); otherwise the return,
  refused under `LiteralTyped@1` (a literal it returns) or `LocalsUsed@1`. -/
  | core {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
      {p : EarlyProgram} {rule : RuleId} {occurrence : WrittenOccurrence} :
      input.slice = slice0 → LexesTo input toks → Slice0Rules.Parsed (toks, program) →
      SurfacePreparation.prepareSurface0 program .admission = .ok p →
      Frontend.CoreRefusals.CoreFirst (routePolicy route) 0 [] (p.bindings.map (·.statement)) p.ret rule
        occurrence →
      Forbids route input rule

/-! ## Where the specification's verdict is located -/

/-- The primary locations the decided record leaves open between the checker and the independent
semantics (findings F1 and F3 of `ConcreteChecks/IndependentSpec/Compare.lean`). An owner ruling
on a finding is a value of its field. -/
structure OpenLocations where
  /-- F1: where a prepared program's `Slice0Rules.LocalsUsed@1` refusal points (the `return`, or
  the unused binder). -/
  localsUsed : EarlyProgram → ConcreteSpec.Surface0.Span → Prop
  /-- F3: where an input's `Slice0Rules.Lexed@2` refusal points (inside the refused unit, or at
  its first byte). -/
  lexed : Source → ConcreteSpec.Surface0.Span → Prop

/-- What the production run reports today at the open locations: an unused local at the return, and
a lexical refusal at `Concrete.Lex.LexicalStop` of the entry file. This is not a ruling. -/
def reportedLocations : OpenLocations where
  localsUsed p span := span = p.returnSpan
  lexed input span := ∃ file, input.project.fileAt input.entryFile = some file ∧
    Concrete.Lex.LexicalStop ⟨file.source.toBytes.toArray⟩ input.entryFile span

/-- Token `k` of `toks` is the first unexpected one: some continuation of the tokens before it has
a derivation (in the latest slice), and no continuation of the tokens through it has one in any
slice. At `k = toks.length` the end of the input is what is unexpected. -/
def FirstUnexpected (toks : List SurfaceToken) (k : Nat) : Prop :=
  k ≤ toks.length ∧
  (∃ tail tree steps, Derives grammar ⟨Fin.last 21⟩ grammar.start (toks.take k ++ tail) tree steps) ∧
  (k < toks.length → ∀ tail required tree steps,
    ¬ Derives grammar required grammar.start (toks.take (k + 1) ++ tail) tree steps)

/-- A `ParseForbids` verdict with its primary location. -/
inductive ParseForbidsAt (input : Source) : RuleId → FileSpan → Prop
  /-- `Parsed@1` is located at the first unexpected token, or at the zero-width end of the entry
  file. -/
  | malformed {toks : List SurfaceToken} {k : Nat} :
      input.slice = slice0 → LexesTo input (toks.map toSurface0Token) →
      (¬ ∃ tree required steps, Derives grammar required grammar.start toks tree steps) →
      FirstUnexpected toks k →
      ParseForbidsAt input ⟨``Slice0Rules.Parsed, 1⟩ ((toks[k]?.map Located.span).getD (eofFileSpan input))
  /-- `AdmittedProduction@3` is located at the first out-of-slice event. -/
  | outsideProduction {toks : List SurfaceToken} {required : Slice} {tree steps events}
      {hit : SliceEvent} {production : ConcreteSpec.GrammarData.ProductionId} :
      input.slice = slice0 → LexesTo input (toks.map toSurface0Token) →
      DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks [] tree steps events →
      firstOutOfSlice slice0 events = some hit → hit.cause = .production production →
      ParseForbidsAt input ⟨``Slice0Rules.AdmittedProduction, 3⟩ hit.span
  /-- `DecimalLiteral@1` is located at the first out-of-slice event. -/
  | nonDecimal {toks : List SurfaceToken} {required : Slice} {tree steps events}
      {hit : SliceEvent} {radix : ConcreteSpec.Surface0.Radix} :
      input.slice = slice0 → LexesTo input (toks.map toSurface0Token) →
      DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks [] tree steps events →
      firstOutOfSlice slice0 events = some hit → hit.cause = .nonDecimal radix →
      ParseForbidsAt input ⟨``Slice0Rules.DecimalLiteral, 1⟩ hit.span

theorem ParseForbidsAt.forbids {input : Source} {rule : RuleId} {location : FileSpan}
    (forbidden : ParseForbidsAt input rule location) : ParseForbids input rule := by
  cases forbidden with
  | malformed slice lexes none _ => exact .malformed slice lexes none
  | outsideProduction slice lexes trace first cause => exact .outsideProduction slice lexes trace first cause
  | nonDecimal slice lexes trace first cause => exact .nonDecimal slice lexes trace first cause

/-- The specification forbids `input` under `rule` (`ForbidsAt.forbids`), and the violation is
located at the given span, with the rulings `rulings` on the two open locations. The locations of
`EntryName@1`, `FreshLocal@1`, `ExpectedTypeLiteral@1` and `LiteralTyped@1` are those of
`FirstViolation` and `CoreFirst`; the decided record names none for them (see the header). -/
inductive ForbidsAt (rulings : OpenLocations) (route : Route) (input : Source) : RuleId → FileSpan → Prop
  | lexical {file : ConcreteSpec.Core.SourcePathSpan.File} {location : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → input.project.fileAt input.entryFile = some file →
      (¬ ∃ toks, Slice0Rules.Lexed (file.source.toBytes, toks)) → rulings.lexed input location →
      ForbidsAt rulings route input ⟨``Slice0Rules.Lexed, 2⟩ (surfaceFileSpan location)
  | parse {rule : RuleId} {location : FileSpan} :
      ParseForbidsAt input rule location → ForbidsAt rulings route input rule location
  | surface {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
      {rule : RuleId} {location : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → LexesTo input toks → Slice0Rules.Parsed (toks, program) →
      Frontend.SurfaceRefusals.FirstViolation program rule location →
      ForbidsAt rulings route input rule (surfaceFileSpan location)
  /-- `LiteralTyped@1` at the literal's operand, or `AdditionFits@1` at the addition. -/
  | core {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
      {p : EarlyProgram} {rule : RuleId} {occurrence : WrittenOccurrence}
      {location : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → LexesTo input toks → Slice0Rules.Parsed (toks, program) →
      SurfacePreparation.prepareSurface0 program .admission = .ok p →
      Frontend.CoreRefusals.CoreFirst (routePolicy route) 0 [] (p.bindings.map (·.statement)) p.ret rule
        occurrence → rule ≠ ⟨``Slice0Rules.LocalsUsed, 1⟩ →
      Frontend.CoreRefusals.occurrenceSpan p occurrence = some location →
      ForbidsAt rulings route input rule (surfaceFileSpan location)
  | localsUsed {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
      {p : EarlyProgram} {occurrence : WrittenOccurrence} {location : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → LexesTo input toks → Slice0Rules.Parsed (toks, program) →
      SurfacePreparation.prepareSurface0 program .admission = .ok p →
      Frontend.CoreRefusals.CoreFirst (routePolicy route) 0 [] (p.bindings.map (·.statement)) p.ret
        ⟨``Slice0Rules.LocalsUsed, 1⟩ occurrence → rulings.localsUsed p location →
      ForbidsAt rulings route input ⟨``Slice0Rules.LocalsUsed, 1⟩ (surfaceFileSpan location)

theorem ForbidsAt.forbids {rulings : OpenLocations} {route : Route} {input : Source} {rule : RuleId}
    {location : FileSpan} (forbidden : ForbidsAt rulings route input rule location) :
    Forbids route input rule := by
  cases forbidden with
  | lexical slice found none _ => exact .lexical slice found none
  | parse parseForbidden => exact .parse parseForbidden.forbids
  | surface slice lexes parsed first => exact .surface slice lexes parsed first
  | core slice lexes parsed prepared first _ _ => exact .core slice lexes parsed prepared first
  | localsUsed slice lexes parsed prepared first _ => exact .core slice lexes parsed prepared first

/-- **The open locations are conditional on their rulings.** A verdict located as the production
run reports it is located as the rulings `rulings` say, if F1 is ruled to admit the `return` and
F3 to admit `Concrete.Lex.LexicalStop`. Every other rule needs neither premise: with
`rulings := ⟨fun _ _ => True, fun _ _ => True⟩` both hold trivially. -/
theorem ForbidsAt.ruled {rulings : OpenLocations} {route : Route} {input : Source} {rule : RuleId}
    {location : FileSpan} (f1 : ∀ p : EarlyProgram, rulings.localsUsed p p.returnSpan)
    (f3 : ∀ span, reportedLocations.lexed input span → rulings.lexed input span)
    (forbidden : ForbidsAt reportedLocations route input rule location) :
    ForbidsAt rulings route input rule location := by
  cases forbidden with
  | lexical slice found none stop => exact .lexical slice found none (f3 _ stop)
  | parse parseForbidden => exact .parse parseForbidden
  | surface slice lexes parsed first => exact .surface slice lexes parsed first
  | core slice lexes parsed prepared first decided located =>
    exact .core slice lexes parsed prepared first decided located
  | localsUsed slice lexes parsed prepared first atReturn =>
    cases atReturn
    exact .localsUsed slice lexes parsed prepared first (f1 _)

/-- The digit-limit measurement of the entry file at `span`: `limit` is the scanner's configured
limit, and reading the file as trivia and complete tokens reaches an integer literal whose digit
run `Slice0Rules.WithinLimit` refuses against it; the literal through the first digit past the
limit is an integer literal, and `span` is that digit's span in the entry file
(`Concrete.Lex.DigitRunExceeds`, stated with the lexical relation's judgments, not the scanner's
tag). -/
def DigitLimitMeasured (input : Source) (limit : Nat) (span : ConcreteSpec.Surface0.Span) : Prop :=
  limit = Concrete.Lex.integerDigitLimit ∧ ∃ file, input.project.fileAt input.entryFile = some file ∧
    Concrete.Lex.DigitRunExceeds ⟨file.source.toBytes.toArray⟩ input.entryFile limit span

/-- The class of a backend stage failure. -/
inductive BackendClass
  /-- A resource limit of a backend stage: SSA validation work, frame slots, trap capacity or an
  LCB resource limit. -/
  | resource
  /-- Backend policy: the profile, a feature, a target, linking or a multiply width the backend
  does not support. -/
  | policy
  /-- A validator or internal check refuses: a validation failure, invalid stage input, an invalid
  LCB job or unavailable certification (validator incompleteness or a compiler defect). -/
  | validator
  deriving DecidableEq

/-- The class of a stage failure, by its form. -/
def backendClass : StageFailure → BackendClass
  | .resource _ | .invalidLCBJob (.admission (.resourceLimit ..)) => .resource
  | .unsupportedProfile _ | .unsupportedFeature .. | .lcbLinkingUnavailable
  | .invalidLCBJob (.admission (.unsupported _))
  | .invalidLCBJob (.admission (.unsupportedHighMultiplyWidth ..))
  | .invalidLCBJob (.unsupported _) | .invalidLCBJob (.unsupportedTarget _) => .policy
  | .admission _ | .invalidInput _ | .validationFailed .. | .invalidLCBJob _ => .validator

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
  /-- The specification forbids the input under exactly the reported rule, and the reported primary
  span is the violation's location (`ForbidsAt`; the two open locations as `reportedLocations`). -/
  | forbidden {failure : Failure} {cause : RefusalCause} :
      failure.sourceCause = some cause →
      ForbidsAt reportedLocations route input cause.rule cause.primary →
      Verdict profile route input failure
  /-- A resource limit, not a language rule: the reported limit is the configured one, the entry
  file has a digit run that `Slice0Rules.WithinLimit@1` refuses against it, and the reported span
  is its first digit past the limit, through which the literal is valid (`DigitLimitMeasured`).
  The program may be valid. -/
  | digitLimit {limit : Nat} {span : ConcreteSpec.Surface0.Span} :
      input.slice = slice0 → DigitLimitMeasured input limit span →
      Verdict profile route input (.lex (.source (.lexical (.digitLimit limit) span)))
  /-- A backend stage refuses a program the front end accepts with a resource limit
  (`BackendClass.resource`), and the failure reports no source cause: each backend stage's
  refusal contract excludes a checker refusal (`backend_failure`). -/
  | backendResource {failure : StageFailure} :
      FrontAccepts profile route input → (Failure.stage failure).sourceCause = none →
      backendClass failure = .resource → Verdict profile route input (.stage failure)
  /-- As `backendResource`, refused by backend policy (`BackendClass.policy`). -/
  | backendPolicy {failure : StageFailure} :
      FrontAccepts profile route input → (Failure.stage failure).sourceCause = none →
      backendClass failure = .policy → Verdict profile route input (.stage failure)
  /-- As `backendResource`, refused by a validator or an internal check
  (`BackendClass.validator`). -/
  | backendValidator {failure : StageFailure} :
      FrontAccepts profile route input → (Failure.stage failure).sourceCause = none →
      backendClass failure = .validator → Verdict profile route input (.stage failure)

/-- A backend failure with no source cause, of a program the front end accepts, has a verdict:
the backend class of its form. -/
theorem Verdict.backend {profile : Profile} {route : Route} {input : Source}
    {failure : StageFailure} (accepted : FrontAccepts profile route input)
    (none : (Failure.stage failure).sourceCause = none) :
    Verdict profile route input (.stage failure) := by
  cases cls : backendClass failure
  · exact .backendResource accepted none cls
  · exact .backendPolicy accepted none cls
  · exact .backendValidator accepted none cls

/-- The production run stops at the scanner's digit limit, with the measurement that
`Slice0Rules.WithinLimit@1` fails (`DigitLimitMeasured`): a resource refusal that precedes every
later stage and may preempt any language rule. -/
def DigitLimited (profile : Profile) (route : Route) (input : Source) : Prop :=
  ∃ limit span, run (production profile) route input =
    .error (.lex (.source (.lexical (.digitLimit limit) span))) ∧ DigitLimitMeasured input limit span

/-! ## The lexical stage -/

/-- The registered lexer's stream projects to the scanner's parser view of the entry file
(`Parse.lexStream_surfaceTokens_eq`). -/
private theorem scanned_of_lexStream {input : Source} {stream : TokenStream}
    (lexed : Concrete.Lex.lexStream input = .ok stream) :
    ∃ file, input.project.fileAt input.entryFile = some file ∧ ∃ scanned,
      Concrete.Lex.lexLossless ⟨file.source.toBytes.toArray⟩ input.entryFile = .ok scanned ∧
      Parse.surfaceTokens stream = scanned.parserView := by
  cases found : input.project.fileAt input.entryFile with
  | none =>
    have refuses : LexRefuses input (.missingFile input.entryFile) := by simp [LexRefuses, found]
    rw [(Concrete.Lex.Bridge.lexStream_refuses input _).mpr refuses] at lexed
    cases lexed
  | some file =>
    have scanned := Parse.lexStream_surfaceTokens_eq found lexed
    unfold Concrete.Lex.lex at scanned
    cases scan : Concrete.Lex.lexLossless ⟨file.source.toBytes.toArray⟩ input.entryFile with
    | error _ => rw [scan] at scanned; cases scanned
    | ok stream' =>
      rw [scan] at scanned
      exact ⟨file, rfl, stream', scan, (Except.ok.inj scanned).symm⟩

/-- The registered lexer's stream carries the lexical stage's token list. -/
theorem lexesTo_of_lexStream {input : Source} {stream : TokenStream}
    (lexed : Concrete.Lex.lexStream input = .ok stream) : LexesTo input (Parse.surfaceTokens stream) := by
  obtain ⟨file, found, scanned, scan, tokens⟩ := scanned_of_lexStream lexed
  exact ⟨file, found, tokens ▸ Concrete.Lex.lexLossless_correct scan⟩

/-- The registered lexer produces the lexical stage's token list, unless it stops at the digit
limit (scanner completeness, `Concrete.Lex.lexLossless_complete`). -/
theorem lexStream_of_lexesTo {input : Source} {toks : List ConcreteSpec.Surface0.Token}
    (lexes : LexesTo input toks) :
    (∃ stream, Concrete.Lex.lexStream input = .ok stream ∧ Parse.surfaceTokens stream = toks) ∨
      ∃ limit span, Concrete.Lex.lexStream input = .error (.source (.lexical (.digitLimit limit) span)) := by
  obtain ⟨file, found, derivation⟩ := lexes
  rcases Concrete.Lex.lexLossless_complete derivation with ⟨scanned, scan, view⟩ | ⟨limit, span, limited⟩
  · left
    cases lexed : Concrete.Lex.lexStream input with
    | ok stream =>
      obtain ⟨file', found', scanned', scan', tokens⟩ := scanned_of_lexStream lexed
      rw [found] at found'
      cases found'
      rw [scan] at scan'
      cases scan'
      exact ⟨stream, rfl, tokens.trans view⟩
    | error r =>
      have refuses := (Concrete.Lex.Bridge.lexStream_refuses input r).mp lexed
      unfold LexRefuses at refuses
      rw [found] at refuses
      cases r with
      | missingFile => exact (refuses : False).elim
      | source cause =>
        change Concrete.Lex.lexLossless _ _ = _ at refuses
        rw [scan] at refuses
        cases refuses
  · right
    refine ⟨limit, span, (Concrete.Lex.Bridge.lexStream_refuses input _).mpr ?_⟩
    unfold LexRefuses
    rw [found]
    exact limited

/-- The lexical stage's token list is unique. -/
theorem lexesTo_unique {input : Source} {toks toks' : List ConcreteSpec.Surface0.Token}
    (lexes : LexesTo input toks) (lexes' : LexesTo input toks') : toks = toks' := by
  obtain ⟨file, found, derivation⟩ := lexes
  obtain ⟨file', found', derivation'⟩ := lexes'
  rw [found] at found'
  cases found'
  exact Concrete.Lex.lexes_unique derivation derivation'

/-- A lexical derivation of the entry file contradicts `Slice0Rules.Lexed@2` failing on it. -/
private theorem lexed_of_lexesTo {input : Source} {file : ConcreteSpec.Core.SourcePathSpan.File}
    {toks : List ConcreteSpec.Surface0.Token} (found : input.project.fileAt input.entryFile = some file)
    (lexes : LexesTo input toks) : ∃ toks, Slice0Rules.Lexed (file.source.toBytes, toks) := by
  obtain ⟨file', found', derivation⟩ := lexes
  rw [found] at found'
  cases found'
  exact ⟨_, Concrete.Lex.lexes_relabel derivation ⟨0⟩⟩

/-- A digit-limit refusal of the registered lexer carries the measurement
(`Concrete.Lex.lexLossless_digitLimit`). -/
theorem measured_of_lexStream {input : Source} {limit : Nat} {span : ConcreteSpec.Surface0.Span}
    (refused : Concrete.Lex.lexStream input = .error (.source (.lexical (.digitLimit limit) span))) :
    DigitLimitMeasured input limit span := by
  have refuses := (Concrete.Lex.Bridge.lexStream_refuses input _).mp refused
  unfold LexRefuses at refuses
  cases found : input.project.fileAt input.entryFile with
  | none =>
    rw [found] at refuses
    cases refuses
  | some file =>
    rw [found] at refuses
    obtain ⟨same, measured⟩ := Concrete.Lex.lexLossless_digitLimit refuses
    exact ⟨same, file, found, measured⟩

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

/-! ## Out-of-slice events cite the rule's judgment -/

/-- Every recognition row is dated no earlier than each terminal it reads. -/
private theorem row_terminals_dated :
    ∀ id ∈ ConcreteSpec.GrammarData.productionIds, id.row.rhs.all (fun
      | .t t => decide (ConcreteSpec.Surface0.terminalFirstSlice t ≤ id.row.firstSlice)
      | .n _ => true) = true := by
  decide

private theorem mem_productions {p : Production earlyValue}
    (member : p ∈ earlySharedGrammar.productions.toList) : p = earlyProduction p.id := by
  have listed : p ∈ ConcreteSpec.GrammarData.productionIds.map earlyProduction := member
  obtain ⟨id, -, rfl⟩ := List.mem_map.mp listed
  rfl

/-- A token whose out-of-slice event cites its production is dated by its terminal. -/
private theorem required_of_production_cause {prodId id : ConcreteSpec.GrammarData.ProductionId} {value : TokenValue}
    (cause : tokenUnsupportedCause prodId value = .production id) :
    prodId = id ∧ (earlySharedGrammar.required value).val =
      ConcreteSpec.Surface0.terminalFirstSlice value.kind := by
  cases value with
  | integer n radix suffix =>
    cases radix with
    | decimal =>
      refine ⟨UnsupportedCause.production.inj cause, ?_⟩
      cases suffix with
      | none => rfl
      | some ty => cases ty <;> rfl
    | binary | octal | hexadecimal => cases cause
  | fixed kind plain =>
    refine ⟨UnsupportedCause.production.inj cause, ?_⟩
    cases kind <;> (try cases plain) <;> rfl
  | name | stringLiteral | byteLiteral | label => exact ⟨UnsupportedCause.production.inj cause, rfl⟩

/-- **Out-of-slice events cite the rule's judgment.** In every derivation trace of the slice-0
grammar, an event beyond slice 0 that cites a production cites one `Slice0Rules.AdmittedProduction`
refuses, and one that cites a non-decimal radix cites one `Slice0Rules.DecimalLiteral` refuses. -/
theorem trace_outOfSlice_refused {slice : Slice} {eof : FileSpan} {n : Fin _} {pos : Nat}
    {toks rest : List SurfaceToken} {value : earlySharedGrammar.value n} {steps : Nat}
    {events : List SliceEvent}
    (h : DerivesTrace earlySharedGrammar slice eof n pos toks rest value steps events) :
    ∀ event ∈ events, slice0.val < event.slice.val →
      (∀ id, event.cause = .production id → ¬ Slice0Rules.AdmittedProduction id) ∧
      ∀ radix, event.cause = .nonDecimal radix → ¬ Slice0Rules.DecimalLiteral radix :=
  DerivesTrace.rec
    (motive_1 := fun _ _ _ _ _ _ events _ => ∀ event ∈ events, slice0.val < event.slice.val →
      (∀ id, event.cause = .production id → ¬ Slice0Rules.AdmittedProduction id) ∧
      ∀ radix, event.cause = .nonDecimal radix → ¬ Slice0Rules.DecimalLiteral radix)
    (motive_2 := fun prodId rhs _ _ _ _ _ events _ => (∀ s ∈ rhs, s ∈ (earlyProduction prodId).rhs) →
      ∀ event ∈ events, slice0.val < event.slice.val →
      (∀ id, event.cause = .production id → ¬ Slice0Rules.AdmittedProduction id) ∧
      ∀ radix, event.cause = .nonDecimal radix → ¬ Slice0Rules.DecimalLiteral radix)
    (fun p _ _ _ _ _ _ member _ _ ih event mem later => by
      have same := mem_productions member
      rcases List.mem_cons.mp mem with rfl | rest
      · refine ⟨fun id cited admitted => ?_, fun radix cited => by cases cited⟩
        cases UnsupportedCause.production.inj cited
        rw [same] at later
        simp only [earlyProduction] at later
        unfold earlyProductionFirstSlice at later
        split at later
        · exact absurd later (Nat.lt_irrefl _)
        · exact Nat.not_le.mpr later admitted
      · exact ih (fun s hs => by rw [← same]; exact hs) event rest later)
    (fun _ _ _ _ event mem => nomatch mem)
    (fun {prodId kind token _ _ _ _ _ _ _} hkind _ _ ih inRow event mem later => by
      rcases List.mem_cons.mp mem with rfl | rest
      · refine ⟨fun id cited admitted => ?_, fun radix cited => ?_⟩
        · obtain ⟨rfl, required⟩ := required_of_production_cause cited
          change slice0.val < (earlySharedGrammar.required token.value).val at later
          rw [required, hkind] at later
          have row := row_terminals_dated prodId (ConcreteSpec.GrammarData.productionIds_complete prodId)
          have inRhs : Concrete.LL1.Sym.t kind ∈ prodId.row.rhs := by
            have := inRow (.t kind) List.mem_cons_self
            simp only [earlyProduction, earlyRhs, List.mem_map] at this
            obtain ⟨s, hs, same⟩ := this
            cases s with
            | t t => cases same; exact hs
            | n _ => cases same
          have dated := List.all_eq_true.mp row _ inRhs
          simp only [decide_eq_true_eq] at dated
          have admitted' : prodId.row.firstSlice ≤ 0 := admitted
          change 0 < _ at later
          omega
        · intro decimal
          cases token with
          | mk span value =>
            cases value with
            | integer n r suffix =>
              cases r with
              | decimal => cases suffix <;> cases cited
              | binary | octal | hexadecimal => cases decimal; cases cited
            | _ => cases cited
      · exact ih (fun s hs => inRow s (List.mem_cons_of_mem _ hs)) event rest later)
    (fun _ _ ihL ihR inRow event mem later => by
      rcases List.mem_append.mp mem with left | right
      · exact ihL event left later
      · exact ihR (fun s hs => inRow s (List.mem_cons_of_mem _ hs)) event right later)
    h

/-- The first out-of-slice event of a derivation trace cites a production that
`Slice0Rules.AdmittedProduction` refuses, or a radix that `Slice0Rules.DecimalLiteral` refuses
(`trace_outOfSlice_refused`). The rule judgments of `ParseForbids.outsideProduction` and
`ParseForbids.nonDecimal` are these consequences of the trace, first event and cause those
constructors carry. -/
theorem firstOutOfSlice_refused {eof : FileSpan} {toks : List SurfaceToken} {required : Slice}
    {tree steps events} {hit : SliceEvent}
    (trace : DerivesTrace grammar required eof grammar.start 0 toks [] tree steps events)
    (first : firstOutOfSlice slice0 events = some hit) :
    (∀ production, hit.cause = .production production →
      ¬ Slice0Rules.AdmittedProduction production) ∧
      ∀ radix, hit.cause = .nonDecimal radix → ¬ Slice0Rules.DecimalLiteral radix := by
  obtain ⟨pre, post, decomposed, -, later⟩ := (firstOutOfSlice_eq_some_iff slice0 events hit).mp first
  have member : hit ∈ events := decomposed ▸ List.mem_append_right pre List.mem_cons_self
  exact trace_outOfSlice_refused trace hit member later

/-! ## Parser stage -/

/-- A stream whose complete derivation has an event beyond slice 0 has no slice-0 derivation:
a slice-0 derivation would have a trace (`derives_exists_trace`), the certified table makes it
the given one (`derivesTrace_unique`), and its events are all dated within slice 0
(`derivesTrace_props`). -/
theorem no_slice0_of_trace {eof : FileSpan} {toks : List SurfaceToken} {required : Slice}
    {tree steps events} {hit : SliceEvent}
    (trace : DerivesTrace grammar required eof grammar.start 0 toks [] tree steps events)
    (first : firstOutOfSlice slice0 events = some hit) :
    ¬ ∃ tree steps, Derives grammar slice0 grammar.start toks tree steps := by
  rintro ⟨_, _, derived⟩
  obtain ⟨events', trace'⟩ := derives_exists_trace eof derived 0 []
  have same := (derivesTrace_unique (sliceParser slice0).table trace trace').2.2
  subst same
  obtain ⟨pre, post, decomposed, -, later⟩ := (firstOutOfSlice_eq_some_iff slice0 events hit).mp first
  have member : hit ∈ events := decomposed ▸ List.mem_append_right pre List.mem_cons_self
  have bounded := ((derivesTrace_props trace').2.1 hit member).2.2
  exact Nat.lt_irrefl _ (Nat.lt_of_lt_of_le later bounded)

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

/-- The start symbol of the registered grammar has a production. -/
private theorem grammar_start_row : ∃ p ∈ grammar.productions.toList, p.lhs = grammar.start :=
  ⟨grammar.productions.toList[0], List.getElem_mem _, by decide⟩

/-- **Parser-stage refusal soundness.** On a slice-0 source, every parser refusal of the
production run, on either route and at every profile, reports a source cause, and the parser
stage of the specification forbids the input under exactly that cause's rule, at exactly its
primary span. -/
theorem parse_refusal_sound {profile : Profile} {route : Route} {input : Source}
    {refusal : ParseRefusal} (slice : input.slice = slice0)
    (ran : run (production profile) route input = .error (.parse refusal)) :
    ∃ cause, (Failure.parse refusal).sourceCause = some cause ∧
      ParseForbidsAt input cause.rule cause.primary := by
  obtain ⟨stream, lexed, parsed⟩ := run_parse ran
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have source : stream.parserView.source = input := lexes.1
  have wf : stream.parserView.WF := lexes.2.1
  have spec := lexesTo_of_lexStream lexed
  cases refusal with
  | invalidStream span reason =>
    have bad := (parserEngine_invalidStream_iff (sliceParser slice0) _ span reason).mp parsed
    rw [show stream.parserView.invalidLocation = none from wf] at bad
    cases bad
  | malformed rule cause span =>
    obtain ⟨k, bound, located, viable, atEnd, unexpected⟩ :=
      parserEngine_malformed_viable_prefix (sliceParser slice0) earlySharedGrammar_productive
        grammar_start_row _ rule cause span parsed
    obtain ⟨issue, reported, rule, primary⟩ := RefusalCause.ofParseRefusal?_malformed rule cause span
    refine ⟨_, reported, ?_⟩
    rw [rule, primary, located, source, ← Array.getElem?_toList]
    refine .malformed slice spec ((sliceParser_malformed_iff slice0 _ wf).mp ⟨_, _, _, parsed⟩)
      ⟨by simpa using bound, viable, fun inside => (unexpected fun ended => ?_).2⟩
    have := atEnd ended
    rw [Array.length_toList] at inside
    omega
  | unsupported rule cause span required =>
    obtain ⟨-, -, -, ⟨tree, steps, events, trace⟩, every⟩ :=
      parserEngine_unsupported_first_witness (sliceParser slice0) _ rule cause span required parsed
    rw [source] at every trace
    rw [slice] at every
    obtain ⟨-, -, -, -, hit, -, -, -, -, hitSpan, hitCause, first, -⟩ := every required tree steps events trace
    cases cause with
    | production id =>
      obtain ⟨reported, rule, primary⟩ :=
        RefusalCause.ofParseRefusal?_unsupported_production rule id span required
      refine ⟨_, reported, ?_⟩
      rw [rule, primary, ← hitSpan]
      exact .outsideProduction slice spec trace first hitCause
    | nonDecimal radix =>
      obtain ⟨reported, rule, primary⟩ :=
        RefusalCause.ofParseRefusal?_unsupported_nonDecimal rule radix span required
      refine ⟨_, reported, ?_⟩
      rw [rule, primary, ← hitSpan]
      exact .nonDecimal slice spec trace first hitCause

/-- The registered parser's unsupported refusal of a stream whose derivation's first
out-of-slice event is `hit`, from that derivation. -/
private theorem unsupported_of_trace {input : Source} {stream : TokenStream} {required : Slice}
    {tree steps events} {hit : SliceEvent} (slice : input.slice = slice0) (lexes : Lexes input stream)
    (trace : DerivesTrace grammar required (eofFileSpan input) grammar.start 0
      stream.parserView.tokens.toList [] tree steps events)
    (first : firstOutOfSlice slice0 events = some hit) :
    ∃ rule least, ((sliceParser slice0).run stream.parserView).2 =
      some (.error (.unsupported rule hit.cause hit.span least)) := by
  have none0 := no_slice0_of_trace trace first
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
  obtain ⟨-, -, -, -, hit', -, -, -, -, hitSpan, hitCause, first', -⟩ := every required tree steps events trace
  rw [first] at first'
  cases first'
  exact ⟨rule, least, hitSpan ▸ hitCause ▸ parsed⟩

open Frontend.GrammarTransport in
/-- The recognition tokens of the parser stage and the registered stream's have the same lexical
projection, unless the registered lexer stops at the digit limit. -/
private theorem registered_tokens {input : Source} {toks : List SurfaceToken}
    (lexes : LexesTo input (toks.map toSurface0Token)) :
    (∃ stream, Concrete.Lex.lexStream input = .ok stream ∧
      SameProjection toks stream.parserView.tokens.toList) ∨
      ∃ limit span, Concrete.Lex.lexStream input = .error (.source (.lexical (.digitLimit limit) span)) := by
  rcases lexStream_of_lexesTo lexes with ⟨stream, lexed, tokens⟩ | limited
  · exact .inl ⟨stream, lexed, tokens.symm⟩
  · exact .inr limited

/-- The production run stops at the registered lexer's digit-limit refusal. -/
private theorem run_of_digitLimit {profile : Profile} (route : Route) {input : Source}
    (limited : ∃ limit span, Concrete.Lex.lexStream input = .error (.source (.lexical (.digitLimit limit) span))) :
    DigitLimited profile route input := by
  obtain ⟨limit, span, lexed⟩ := limited
  refine ⟨limit, span, ?_, measured_of_lexStream lexed⟩
  rw [run_eq, lexed]
  rfl

open Frontend.GrammarTransport in
/-- **The parser stage's primary span.** For a slice-0 source whose parser-stage tokens have a
complete derivation with first out-of-slice event `hit`, the production run reports a parser
failure whose cause's primary span is exactly `hit`'s span, and whose rule is
`Slice0Rules.AdmittedProduction@3` if `hit` cites a production and `Slice0Rules.DecimalLiteral@1`
if it cites a radix, unless the run stops first at the scanner's digit limit. -/
theorem unsupported_refusal_primary {profile : Profile} {route : Route} {input : Source}
    {toks : List SurfaceToken} {required : Slice} {tree steps events} {hit : SliceEvent}
    (slice : input.slice = slice0) (spec : LexesTo input (toks.map toSurface0Token))
    (trace : DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks [] tree steps events)
    (first : firstOutOfSlice slice0 events = some hit) :
    (∃ refusal cause, run (production profile) route input = .error (.parse refusal) ∧
      (Failure.parse refusal).sourceCause = some cause ∧ cause.primary = hit.span ∧
      (∀ production, hit.cause = .production production →
        cause.rule = ⟨``Slice0Rules.AdmittedProduction, 3⟩) ∧
      ∀ radix, hit.cause = .nonDecimal radix → cause.rule = ⟨``Slice0Rules.DecimalLiteral, 1⟩) ∨
      DigitLimited profile route input := by
  rcases registered_tokens spec with ⟨stream, lexed, same⟩ | limited
  · have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
    obtain ⟨_, _, trace'⟩ := derivesTrace_transport trace same rfl
    obtain ⟨unsupportedRule, least, parsed⟩ := unsupported_of_trace slice lexes trace' first
    cases hitCause : hit.cause with
    | production id =>
      rw [hitCause] at parsed
      obtain ⟨reported, citation, primary⟩ :=
        RefusalCause.ofParseRefusal?_unsupported_production unsupportedRule id hit.span least
      exact .inl ⟨_, _, run_of_parse route lexed parsed, reported, primary, fun _ _ => citation,
        fun _ cited => by cases cited⟩
    | nonDecimal radix =>
      rw [hitCause] at parsed
      obtain ⟨reported, citation, primary⟩ :=
        RefusalCause.ofParseRefusal?_unsupported_nonDecimal unsupportedRule radix hit.span least
      exact .inl ⟨_, _, run_of_parse route lexed parsed, reported, primary,
        (fun _ cited => by cases cited), fun _ _ => citation⟩
  · exact .inr (run_of_digitLimit route limited)

open Frontend.GrammarTransport in
/-- **Parser-stage refusal completeness.** Every input the parser stage of the specification
forbids is refused by the production run, on either route and at every profile, with a parser
failure whose reported cause cites exactly that rule, unless the run stops first at the scanner's
digit limit. -/
theorem parse_refusal_complete {profile : Profile} {route : Route} {input : Source} {rule : RuleId}
    (forbidden : ParseForbids input rule) :
    (∃ refusal cause, run (production profile) route input = .error (.parse refusal) ∧
      (Failure.parse refusal).sourceCause = some cause ∧ cause.rule = rule) ∨
      DigitLimited profile route input := by
  cases forbidden with
  | malformed slice spec none =>
    rcases registered_tokens spec with ⟨stream, lexed, same⟩ | limited
    · have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
      have none' : ¬ ∃ tree required steps,
          Derives grammar required grammar.start stream.parserView.tokens.toList tree steps :=
        fun ⟨_, required, _, derived⟩ =>
          none (let ⟨tree, steps, back⟩ := derives_transport derived same.symm; ⟨tree, required, steps, back⟩)
      obtain ⟨malformedRule, cause, span, parsed⟩ :=
        (sliceParser_malformed_iff slice0 _ lexes.2.1).mpr none'
      obtain ⟨issue, reported, citation, -⟩ := RefusalCause.ofParseRefusal?_malformed malformedRule cause span
      exact .inl ⟨_, _, run_of_parse route lexed parsed, reported, citation⟩
    · exact .inr (run_of_digitLimit route limited)
  | outsideProduction slice spec trace first hitCause =>
    rcases unsupported_refusal_primary (profile := profile) (route := route) slice spec trace first with
      ⟨refusal, cause, ran, reported, -, production, -⟩ | limited
    · exact .inl ⟨refusal, cause, ran, reported, production _ hitCause⟩
    · exact .inr limited
  | nonDecimal slice spec trace first hitCause =>
    rcases unsupported_refusal_primary (profile := profile) (route := route) slice spec trace first with
      ⟨refusal, cause, ran, reported, -, -, radix⟩ | limited
    · exact .inl ⟨refusal, cause, ran, reported, radix _ hitCause⟩
    · exact .inr limited

open Frontend.GrammarTransport in
/-- A complete derivation over the parser stage's tokens contradicts a malformed verdict. -/
private theorem malformed_conflict {input : Source} {toks toks' : List SurfaceToken}
    {required : Slice} {tree steps events}
    (lexes : LexesTo input (toks.map toSurface0Token)) (lexes' : LexesTo input (toks'.map toSurface0Token))
    (none : ¬ ∃ tree required steps, Derives grammar required grammar.start toks tree steps)
    (trace : DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks' [] tree steps events) :
    False :=
  let ⟨tree, steps, moved⟩ := derives_transport (derivesTrace_to_derives trace) (lexesTo_unique lexes' lexes)
  none ⟨tree, required, steps, moved⟩

open Frontend.GrammarTransport in
/-- Two traces over the parser stage's tokens have the same first out-of-slice event. -/
private theorem first_unique {input : Source} {toks toks' : List SurfaceToken}
    {required required' : Slice} {tree tree' steps steps' events events'} {hit hit' : SliceEvent}
    (lexes : LexesTo input (toks.map toSurface0Token)) (lexes' : LexesTo input (toks'.map toSurface0Token))
    (trace : DerivesTrace grammar required (eofFileSpan input) grammar.start 0 toks [] tree steps events)
    (trace' : DerivesTrace grammar required' (eofFileSpan input) grammar.start 0 toks' [] tree' steps'
      events')
    (first : firstOutOfSlice slice0 events = some hit) (first' : firstOutOfSlice slice0 events' = some hit') :
    hit = hit' := by
  obtain ⟨_, _, moved⟩ := derivesTrace_transport trace' (lexesTo_unique lexes' lexes) rfl
  rw [(derivesTrace_unique (sliceParser slice0).table trace moved).2.2, first'] at first
  exact (Option.some.inj first).symm

/-- The parser stage's verdict on an input is unique: it forbids the input under at most one
rule. The proof uses only the specification: the lexical token list is unique, the grammar reads
only its projection, and the certified table makes slice traces unique. -/
theorem parse_forbids_unique {input : Source} {rule rule' : RuleId}
    (forbidden : ParseForbids input rule) (forbidden' : ParseForbids input rule') : rule = rule' := by
  cases forbidden with
  | malformed _ lexes none =>
    cases forbidden' with
    | malformed => rfl
    | outsideProduction _ lexes' trace' => exact (malformed_conflict lexes lexes' none trace').elim
    | nonDecimal _ lexes' trace' => exact (malformed_conflict lexes lexes' none trace').elim
  | outsideProduction _ lexes trace first cause =>
    cases forbidden' with
    | malformed _ lexes' none => exact (malformed_conflict lexes' lexes none trace).elim
    | outsideProduction => rfl
    | nonDecimal _ lexes' trace' first' cause' =>
      cases first_unique lexes lexes' trace trace' first first'
      rw [cause] at cause'
      cases cause'
  | nonDecimal _ lexes trace first cause =>
    cases forbidden' with
    | malformed _ lexes' none => exact (malformed_conflict lexes' lexes none trace).elim
    | outsideProduction _ lexes' trace' first' cause' =>
      cases first_unique lexes lexes' trace trace' first first'
      rw [cause] at cause'
      cases cause'
    | nonDecimal => rfl

/-! ## The front end after the parser -/

theorem step {ε α β : Type _} {x : Except ε α} {g : ε → Failure} {k : α → Except Failure β}
    {f : Failure} (h : (x.mapError g >>= k) = .error f) :
    (∃ e, x = .error e ∧ f = g e) ∨ ∃ a, x = .ok a ∧ k a = .error f := by
  cases x with
  | error e => exact .inl ⟨e, rfl, (Except.error.inj h).symm⟩
  | ok a => exact .inr ⟨a, rfl, h⟩

theorem last {ε α : Type _} {x : Except ε α} {g : ε → Failure} {f : Failure}
    (h : x.mapError g = .error f) : ∃ e, x = .error e ∧ f = g e := by
  cases x with
  | error e => exact ⟨e, rfl, (Except.error.inj h).symm⟩
  | ok _ => cases h

/-- The parser stage accepts the stream with a slice-0 derivation of the tree `tree`, and the
frozen decoder reads it as the surface program `program`. -/
def ParsedTo (stream : TokenStream) (tree : SyntaxTree) (program : ConcreteSpec.Surface0.Program) :
    Prop :=
  (∃ steps, Derives grammar slice0 grammar.start stream.parserView.tokens.toList (.inl tree) steps) ∧
    Concrete.Elab.surfaceProgram tree = some program

/-- Acceptance with a decodable tree is exactly `Slice0Rules.Parsed@1` of the stream's lexical
tokens (the decoder specification, `earlyGrammar_slice0_equiv`). -/
private theorem parsedTo_iff {stream : TokenStream} {program : ConcreteSpec.Surface0.Program} :
    (∃ tree, ParsedTo stream tree program) ↔ Slice0Rules.Parsed (Parse.surfaceTokens stream, program) := by
  have equiv := earlyGrammar_slice0_equiv stream.parserView.tokens.toList program
  constructor
  · rintro ⟨tree, ⟨steps, derives⟩, decoded⟩
    exact equiv.mp ⟨tree, steps, derives, decoded⟩
  · intro parsed
    obtain ⟨tree, steps, derives, decoded⟩ := equiv.mpr parsed
    exact ⟨tree, ⟨steps, derives⟩, decoded⟩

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
theorem parsed_program {input : Source} {stream : TokenStream}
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
theorem elaborate_program {profile : Profile} {input : Source} {tree : SyntaxTree}
    {program : ConcreteSpec.Surface0.Program} (slice : input.slice = slice0)
    (decoded : Concrete.Elab.surfaceProgram tree = some program) :
    (registry (production profile)).elaborator.run ⟨input, .inl tree⟩ =
      .ok (.pending input.project (.zero program) rfl) := by
  change Concrete.IntegratedCore.elaborate slice0 ⟨input, .inl tree⟩ = _
  rw [Concrete.IntegratedCore.elaborate_slice0_inl input tree slice, decoded]

/-- Surface preparation of a pending slice-0 program, for either purpose. -/
theorem prepare_pending {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} (purpose : SurfacePreparation.Purpose) :
    (AdmissionInput.pending project (.zero program) rfl : AdmissionInput (sliceLanguage slice0)).prepare
        purpose =
      match SurfacePreparation.prepareSurface0 program .admission with
      | .error issue => .error issue
      | .ok body => .ok (CoreInput.ofPrepared project (.zero body) rfl) := by
  rw [AdmissionInput.prepare_pending_zero,
    SurfacePreparation.prepareSurface0_purpose_indep program purpose .admission]
  rfl

/-- The production run's entry invariants up to the elaborator's output, on a slice-0 source the
lexer and parser accept. -/
theorem pending_ready {profile : Profile} {input : Source} {stream : TokenStream}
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

/-- A backend-stage failure other than a checker refusal reports no source cause. -/
private theorem stage_sourceCause {failure : StageFailure}
    (notChecker : ∀ cause, failure ≠ .admission (.refused cause)) :
    (Failure.stage failure).sourceCause = none := by
  cases failure with
  | admission failure =>
    cases failure with
    | refused cause => exact (notChecker cause rfl).elim
    | _ => rfl
  | _ => rfl

/-- The registered emitter's refusal contract, on either backend, excludes a checker refusal. -/
private theorem emit_refusal {profile : Profile} {bir : BIR (sliceLoweringLanguage slice0) profile}
    {failure : StageFailure} (clause : (registry (production profile)).emit.refusal bir failure) :
    (Failure.stage failure).sourceCause = none := by
  obtain ⟨backend, target, maxSlots, maxStack, maxWork⟩ := profile
  cases backend with
  | llvm =>
    rcases clause with ⟨-, rfl⟩ | ⟨-, _, -, rfl⟩ <;> rfl
  | lcb =>
    rcases clause with ⟨-, rfl⟩ | ⟨-, -, rfl⟩ | ⟨-, -, _, -, rfl⟩ | ⟨-, -, -, _, _, -, -, -, rfl⟩ <;> rfl

/-- **Backend failures carry no source cause.** From a well-formed MIR program, the chain from
the MIR passes to the emitter reports only backend-stage failures, each satisfying its stage's
refusal contract (`lowerMemory` refuses no well-formed input; `buildSSA` reports a resource
limit, a validation failure or unsupported residual checks; `buildBIR` a frame-slot limit; the
emitter an unsupported feature, a trap capacity, unavailable linking or an invalid job), none of
which is a checker refusal. The production bundle registers no intra-IR pass. -/
private theorem backend_failure {profile : Profile} {mir : MIR (sliceLoweringLanguage slice0) profile}
    {lowered : Except StageFailure (MIR (sliceLoweringLanguage slice0) profile)} {f : Failure}
    (lowerOk : lowered = .ok mir) (mirWF : MIR.HandoffWF (language := sliceLanguage slice0) mir)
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
    ∃ failure, f = .stage failure ∧ (Failure.stage failure).sourceCause = none := by
  subst lowerOk
  rcases step h with ⟨_, impossible, -⟩ | ⟨_, same, h⟩
  · nomatch impossible
  cases same
  rcases step h with ⟨_, impossible, -⟩ | ⟨mir', passed, h⟩
  · nomatch impossible
  obtain rfl : mir = mir' := Except.ok.inj (passed : Except.ok mir = Except.ok mir')
  have lowerMemory := Memory.Validate.lowerMemory_validated (production profile) rfl
  rcases step h with ⟨e, failed, rfl⟩ | ⟨memory, lowered, h⟩
  · exact (lowerMemory.2 _ e mirWF failed : False).elim
  have memoryWF := (lowerMemory.1 _ memory mirWF lowered).1
  rcases step h with ⟨_, impossible, -⟩ | ⟨memory', passed, h⟩
  · nomatch impossible
  obtain rfl : memory = memory' := Except.ok.inj (passed : Except.ok memory = Except.ok memory')
  have buildSSA := Memory.ReferenceSSA.buildSSA_validated (production profile) rfl
  rcases step h with ⟨e, failed, rfl⟩ | ⟨ssa, built, h⟩
  · refine ⟨e, rfl, stage_sourceCause ?_⟩
    rintro cause rfl
    rcases buildSSA.2 _ _ memoryWF failed with ⟨_, impossible, -⟩ | ⟨_, _, impossible⟩ | ⟨impossible, -⟩ <;>
      cases impossible
  have ssaWF := (buildSSA.1 _ ssa memoryWF built).1
  rcases step h with ⟨_, impossible, -⟩ | ⟨ssa', passed, h⟩
  · nomatch impossible
  obtain rfl : ssa = ssa' := Except.ok.inj (passed : Except.ok ssa = Except.ok ssa')
  have buildBIR := BIR.Build.build_registered_validated (production profile) rfl
  rcases step h with ⟨e, failed, rfl⟩ | ⟨bir, built, h⟩
  · refine ⟨e, rfl, stage_sourceCause ?_⟩
    rintro cause rfl
    exact buildBIR.2 _ _ ssaWF.1 failed
  have birWF := (buildBIR.1 _ bir ssaWF.1 built).1
  rcases step h with ⟨_, impossible, -⟩ | ⟨bir', passed, h⟩
  · nomatch impossible
  obtain rfl : bir = bir' := Except.ok.inj (passed : Except.ok bir = Except.ok bir')
  obtain ⟨e, failed, rfl⟩ := last h
  exact ⟨e, rfl, emit_refusal ((Backend.ValidateEmit.emit_validated (production profile) rfl).2 _ e
    (((production profile).emitEntry_inputInvariant bir).mpr birWF) failed)⟩

private theorem mapError_ok {ε ε' α : Type _} {a : α} {g : ε → ε'} :
    (Except.ok a : Except ε α).mapError g = .ok a := rfl

private theorem ok_bind {ε α β : Type _} {a : α} {k : α → Except ε β} :
    (Except.ok a >>= k) = k a := rfl

/-- **Lexical refusal soundness.** A refusal of the registered lexer on a slice-0 source, other
than the digit limit, is forbidden by the specification under `Slice0Rules.Lexed@2`: the entry
file has no lexical derivation (scanner completeness). Its span is a `Concrete.Lex.LexicalStop` of
the entry file (`Concrete.Lex.lexLossless_stop`). -/
theorem lexical_forbids {route : Route} {input : Source} {issue : LexIssue}
    {span : ConcreteSpec.Surface0.Span} (slice : input.slice = slice0)
    (refused : Concrete.Lex.lexStream input = .error (.source (.lexical issue span)))
    (notLimit : ∀ limit, issue ≠ .digitLimit limit) :
    ForbidsAt reportedLocations route input ⟨``Slice0Rules.Lexed, 2⟩ (surfaceFileSpan span) := by
  have refuses := (Concrete.Lex.Bridge.lexStream_refuses input _).mp refused
  unfold LexRefuses at refuses
  cases found : input.project.fileAt input.entryFile with
  | none =>
    rw [found] at refuses
    cases refuses
  | some file =>
    rw [found] at refuses
    exact .lexical slice found (fun ⟨_, derivation⟩ =>
      Concrete.Lex.lexLossless_refuses_not_lexes refuses notLimit _
        (Concrete.Lex.lexes_relabel derivation input.entryFile))
      ⟨file, found, Concrete.Lex.lexLossless_stop refuses notLimit⟩

/-- A lexer refusal of a slice-0 source with an entry file is forbidden under `Lexed@2` or is the
scanner's digit limit. -/
private theorem lex_verdict {profile : Profile} {route : Route} {input : Source} {r : LexRefusal}
    (wf : Source.WF input) (slice : input.slice = slice0)
    (refused : Concrete.Lex.lexStream input = .error r) : Verdict profile route input (.lex r) := by
  have refuses := (Concrete.Lex.Bridge.lexStream_refuses input r).mp refused
  obtain ⟨file, present⟩ : ∃ file, input.project.fileAt input.entryFile = some file := by
    change (input.project.fileAt input.entryFile).isSome = true at wf
    cases file : input.project.fileAt input.entryFile with
    | none => rw [file] at wf; cases wf
    | some found => exact ⟨found, rfl⟩
  unfold LexRefuses at refuses
  rw [present] at refuses
  cases r with
  | missingFile _ => exact (refuses : False).elim
  | source cause =>
    have scanner := Concrete.Lex.lexLossless_failure (refuses : Concrete.Lex.lexLossless _ _ = _)
    cases cause with
    | lexical issue span =>
      cases issue with
      | digitLimit limit => exact .digitLimit slice (measured_of_lexStream refused)
      | encoding | integer | string | byte | character | comment =>
        exact .forbidden rfl (lexical_forbids slice refused fun _ different => by cases different)
    | parser | surface | core => exact (scanner : False).elim

/-- The checker refusal behind a route's Core-stage refusal of a prepared slice-0 program: the
checker under the route's policy refuses the program's view, and the registered renderer reports
the refusal as `cause`. -/
private theorem refused_view {route : Route} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {p : EarlyProgram} {cause : RefusalCause}
    (refuses : match route with
      | .checked => (CoreInput.ofPrepared project (.zero p) rfl : CoreInput (sliceLanguage slice0)).CheckerRefuses cause
      | .unchecked => (CoreInput.ofPrepared project (.zero p) rfl : CoreInput (sliceLanguage slice0)).StaticRefuses cause) :
    ∃ reason, ConcreteSpec.checkProgramWith (routePolicy route) (AdmissionView.zero p).program = .error reason ∧
      (AdmissionView.zero p).render reason = some cause := by
  have represents : (AdmissionView.zero p).Represents
      (CoreInput.ofPrepared project (.zero p) rfl : CoreInput (sliceLanguage slice0)) := ⟨rfl, rfl, rfl⟩
  cases route with
  | checked =>
    obtain ⟨-, v, reason, view, checked, rendered⟩ := refuses
    cases AdmissionView.unique view represents
    exact ⟨reason, checked, rendered⟩
  | unchecked =>
    obtain ⟨-, v, reason, view, checked, rendered⟩ := refuses
    cases AdmissionView.unique view represents
    exact ⟨reason, checked, rendered⟩

/-- **Core refusal soundness.** A checker refusal of a prepared slice-0 program, under the route's
policy and rendered by the registered renderer, is forbidden by the specification under exactly
the reported rule, at exactly its primary span (`Frontend.CoreRefusals.rendered_first`). -/
theorem core_forbids {route : Route} {input : Source} {toks : List ConcreteSpec.Surface0.Token}
    {program : ConcreteSpec.Surface0.Program} {p : EarlyProgram}
    {reason : ConcreteSpec.Admission.Refusal} {cause : RefusalCause} (slice : input.slice = slice0)
    (spec : LexesTo input toks) (parsed : Slice0Rules.Parsed (toks, program))
    (prepared : SurfacePreparation.prepareSurface0 program .admission = .ok p)
    (refused : ConcreteSpec.checkProgramWith (routePolicy route) (AdmissionView.zero p).program = .error reason)
    (rendered : (AdmissionView.zero p).render reason = some cause) :
    ForbidsAt reportedLocations route input cause.rule cause.primary := by
  obtain ⟨occurrence, location, first, located, primary⟩ :=
    Frontend.CoreRefusals.rendered_first _ prepared refused rendered
  rw [primary]
  by_cases unused : cause.rule = ⟨``Slice0Rules.LocalsUsed, 1⟩
  · rw [unused] at first ⊢
    rw [first.unused_span] at located
    exact .localsUsed slice spec parsed prepared first (Option.some.inj located).symm
  · exact .core slice spec parsed prepared first unused located

/-- A surface-preparation refusal of the program the source derives is forbidden by the
specification under exactly the reported rule, at exactly its primary span
(`Frontend.SurfaceRefusals.prepare_first`). -/
private theorem prepared_forbids {route : Route} {input : Source}
    {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
    {cause : RefusalCause} (slice : input.slice = slice0) (spec : LexesTo input toks)
    (parsed : Slice0Rules.Parsed (toks, program))
    (prepared : SurfacePreparation.prepareSurface0 program .admission = .error cause) :
    ForbidsAt reportedLocations route input cause.rule cause.primary := by
  obtain ⟨location, first, primary⟩ := Frontend.SurfaceRefusals.prepare_first program .admission prepared
  rw [primary]
  exact .surface slice spec parsed first

/-- The checked route's admission refusal of a prepared slice-0 program. -/
private theorem admission_verdict {profile : Profile} {input : Source} {stream : TokenStream}
    {tree : SyntaxTree} {program : ConcreteSpec.Surface0.Program} {e : AdmissionFailure}
    (slice : input.slice = slice0) (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsedTo : ParsedTo stream tree program)
    (refused : (registry (production profile)).admission.run (.pending input.project (.zero program) rfl) =
      .error e) :
    Verdict profile .checked input (.admission e) := by
  have spec := lexesTo_of_lexStream lexed
  have parsed := parsedTo_iff.mp ⟨tree, parsedTo⟩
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
      exact .forbidden rfl (prepared_forbids slice spec parsed prepared)
    | ok body =>
      rw [prepared] at refuses
      obtain ⟨reason, checked, rendered⟩ := refused_view (route := .checked) refuses
      exact .forbidden rfl (core_forbids slice spec parsed prepared checked rendered)
  | fragment reason =>
    cases reason with
    | sliceMismatch expected actual => exact (clause.2.2 (clause.2.1.trans clause.1.symm)).elim
    | _ => exact (clause : False).elim
  | missingLocation | unmappedEvidence => exact (clause : False).elim

/-- **Refusal soundness at the driver entry.** Every refusal of the production run, on either
route and at every profile, is classified by `Verdict`. The input is outside the slice-0 domain;
or the specification forbids it under exactly the reported rule (for an input in the domain,
every lexical refusal other than the digit limit, and every parser, surface and Core-checker
refusal); or it exceeds the scanner's digit limit, a resource limit carrying the measured digit
run at the reported span; or a backend stage refuses a program the front end accepts, with a
failure that reports no source cause, in the class of its form. No other front-end failure
occurs. -/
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
  have spec := lexesTo_of_lexStream lexed
  rcases step ran with ⟨r, parseFail, rfl⟩ | ⟨ast, parsed, ran⟩
  · obtain ⟨cause, reported, forbidden⟩ := parse_refusal_sound slice original
    exact .forbidden reported (.parse forbidden)
  obtain ⟨tree, program, rfl, parsedTo⟩ :=
    parsed_program slice lexes ((parserEntry_run_eq_ok_iff _ _ stream _).mp parsed)
  have ready := pending_ready (profile := profile) slice lexed parsedTo
  have elaborated := elaborate_program (profile := profile) (input := input) slice parsedTo.2
  have specParsed := parsedTo_iff.mp ⟨tree, parsedTo⟩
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
    · have accepted := frontRan
      simp only [front] at frontRan
      change (Concrete.Lex.lexStream input).mapError Failure.lex >>= _ = _ at frontRan
      rw [lexed] at frontRan
      change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
        Failure.parse >>= _ = _ at frontRan
      rw [parsed] at frontRan
      simp only [mapError_ok, ok_bind, elaborated] at frontRan
      have admission := IntegratedCore.admission_validated (production profile) rfl
      have valid := (admission.1 _ admitted ready (mapError_eq_ok.mp frontRan)).1
      have lowerCore := IntegratedCore.lowerCore_validated (production profile) rfl
      unfold afterAdmission at after
      cases lowerRan : (registry (production profile)).lowerCore.run admitted with
      | error e => exact (lowerCore.2 _ e valid lowerRan : False).elim
      | ok mir =>
        obtain ⟨failure, rfl, none⟩ := backend_failure lowerRan (lowerCore.1 _ mir valid lowerRan).1 after
        exact .backend ⟨admitted, accepted⟩ none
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
        exact .forbidden rfl (prepared_forbids slice spec specParsed prepared)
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
      have prep := eligible.2.2
      rw [prepare_pending] at prep
      cases preparedBody : SurfacePreparation.prepareSurface0 program .admission with
      | error _ => rw [preparedBody] at prep; cases prep
      | ok p =>
        rw [preparedBody] at prep
        cases prep
        obtain ⟨reason, checked, rendered⟩ := refused_view (route := .unchecked) refuses
        exact .forbidden rfl (core_forbids slice spec specParsed preparedBody checked rendered)
    have coreWF := ((IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0).1 _ _ eligible.1
      typed).1.2
    have lowerUnchecked := IntegratedCore.lowerUnchecked_validated (production profile) rfl
    cases lowerRan : (registry (production profile)).lowerUnchecked.run core with
    | error e => exact (lowerUnchecked.2 _ e coreWF lowerRan : False).elim
    | ok mir =>
    obtain ⟨failure, rfl, none⟩ := backend_failure lowerRan (lowerUnchecked.1 _ mir coreWF lowerRan).1 ran
    refine .backend ⟨core, ?_⟩ none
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

/-- **Refusal completeness at the driver entry.** Every source the specification forbids under
`rule` is refused by the production run, on either route and at every profile, with a source
cause reporting exactly `rule`, unless the run stops first at the scanner's digit limit
(`DigitLimited`, the resource rule `Slice0Rules.WithinLimit@1`). -/
theorem refusal_complete {profile : Profile} {route : Route} {input : Source} {rule : RuleId}
    (forbidden : Forbids route input rule) :
    (∃ f cause, run (production profile) route input = .error f ∧ f.sourceCause = some cause ∧
      cause.rule = rule) ∨ DigitLimited profile route input := by
  cases forbidden with
  | lexical slice found none =>
    cases lexed : Concrete.Lex.lexStream input with
    | ok stream => exact (none (lexed_of_lexesTo found (lexesTo_of_lexStream lexed))).elim
    | error r =>
      have refuses := (Concrete.Lex.Bridge.lexStream_refuses input r).mp lexed
      have ran : run (production profile) route input = .error (.lex r) := by
        rw [run_eq, lexed]
        rfl
      unfold LexRefuses at refuses
      rw [found] at refuses
      cases r with
      | missingFile => exact (refuses : False).elim
      | source cause =>
        have scanner := Concrete.Lex.lexLossless_failure (refuses : Concrete.Lex.lexLossless _ _ = _)
        cases cause with
        | lexical issue span =>
          cases issue with
          | digitLimit limit => exact .inr ⟨limit, span, ran, measured_of_lexStream lexed⟩
          | encoding | integer | string | byte | character | comment =>
            exact .inl ⟨_, _, ran, rfl, rfl⟩
        | parser | surface | core => exact (scanner : False).elim
  | parse parseForbidden =>
    rcases parse_refusal_complete (profile := profile) (route := route) parseForbidden with
      ⟨refusal, cause, ran, reported, sameRule⟩ | limited
    · exact .inl ⟨.parse refusal, cause, ran, reported, sameRule⟩
    · exact .inr limited
  | @surface toks program _ _ slice spec specParsed violation =>
    rcases lexStream_of_lexesTo spec with ⟨stream, lexed, tokens⟩ | limited
    · subst tokens
      obtain ⟨tree, parsedTo⟩ := parsedTo_iff.mpr specParsed
      have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
      obtain ⟨cause, prepared, sameRule, -⟩ :=
        Frontend.SurfaceRefusals.prepare_first_complete violation .admission
      have parsed := parse_of_parsedTo slice lexes parsedTo
      have elaborated := elaborate_program (profile := profile) (input := input) slice parsedTo.2
      refine .inl ?_
      cases route with
      | checked =>
        refine ⟨.admission (.refused cause), cause, ?_, rfl, sameRule⟩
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
        refine ⟨.stage (.admission (.refused cause)), cause, ?_, rfl, sameRule⟩
        have eligible := eligibility_refuses (profile := profile) slice lexed parsedTo prepared
        rw [run_eq, lexed]
        change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
          Failure.parse >>= _ = _
        rw [parsed]
        simp only [mapError_ok, ok_bind, afterParse, elaborated, eligible]
        rfl
    · exact .inr (run_of_digitLimit route limited)
  | @core toks program p _ _ slice spec specParsed prepared first =>
    rcases lexStream_of_lexesTo spec with ⟨stream, lexed, tokens⟩ | limited
    · subst tokens
      obtain ⟨tree, parsedTo⟩ := parsedTo_iff.mpr specParsed
      have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
      have parsed := parse_of_parsedTo slice lexes parsedTo
      have elaborated := elaborate_program (profile := profile) (input := input) slice parsedTo.2
      have ready := pending_ready (profile := profile) slice lexed parsedTo
      obtain ⟨_, refused, -⟩ := Frontend.CoreRefusals.check_complete (routePolicy route) prepared first
      have sameRule : ∀ {reason cause},
          ConcreteSpec.checkProgramWith (routePolicy route) (AdmissionView.zero p).program = .error reason →
          (AdmissionView.zero p).render reason = some cause → cause.rule = rule := fun checked rendered =>
        let ⟨_, _, selected, _⟩ := Frontend.CoreRefusals.rendered_first _ prepared checked rendered
        (Frontend.CoreRefusals.CoreFirst.unique (Frontend.CoreRefusals.slice0Ctx_nil _) selected first).1
      have represents : (AdmissionView.zero p).Represents
          (CoreInput.ofPrepared input.project (.zero p) rfl : CoreInput (sliceLanguage slice0)) :=
        ⟨rfl, rfl, rfl⟩
      refine .inl ?_
      cases route with
      | checked =>
        have admission := IntegratedCore.admission_validated (production profile) rfl
        cases admitRan : (registry (production profile)).admission.run
            (.pending input.project (.zero program) rfl) with
        | ok admitted =>
          obtain ⟨-, core, prep, same, valid⟩ := (admission.1 _ admitted ready admitRan).2
          rw [prepare_pending, prepared] at prep
          cases prep
          obtain ⟨-, v, view, checked⟩ := same ▸ valid.1
          cases AdmissionView.unique view represents
          obtain ⟨_, ok⟩ := (ConcreteSpec.checkProgram_iff _).mpr checked
          change ConcreteSpec.checkProgram (AdmissionView.zero p).program = _ at refused
          rw [ok] at refused
          cases refused
        | error e =>
          have clause := admission.2 _ e ready admitRan
          cases e with
          | refused cause =>
            have refuses : AdmissionInput.CheckerRefuses _ cause := clause.2
            unfold AdmissionInput.CheckerRefuses at refuses
            rw [prepare_pending, prepared] at refuses
            obtain ⟨reason, checked, rendered⟩ := refused_view (route := .checked) refuses
            refine ⟨.admission (.refused cause), cause, ?_, rfl, sameRule checked rendered⟩
            have frontRefused : front (production profile) input = .error (.admission (.refused cause)) := by
              simp only [front]
              change (Concrete.Lex.lexStream input).mapError Failure.lex >>= _ = _
              rw [lexed]
              change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
                Failure.parse >>= _ = _
              rw [parsed]
              simp only [mapError_ok, ok_bind, elaborated, admitRan]
              rfl
            rw [run_checked, frontRefused]
            rfl
          | fragment reason =>
            cases reason with
            | sliceMismatch expected actual => exact (clause.2.2 (clause.2.1.trans clause.1.symm)).elim
            | _ => exact (clause : False).elim
          | missingLocation | unmappedEvidence => exact (clause : False).elim
      | unchecked =>
        have eligibility := eligibilityEntry_validated (sliceLanguage slice0) slice0
        cases eligRan : (registry (production profile)).eligibility.run
            (.pending input.project (.zero program) rfl) with
        | error e =>
          obtain ⟨_, prep, -⟩ : ∃ reported, (AdmissionInput.pending input.project (.zero program) rfl :
              AdmissionInput (sliceLanguage slice0)).prepare .eligibility = .error reported ∧
              e = .admission (.refused reported) := eligibility.2 _ e ready eligRan
          rw [prepare_pending, prepared] at prep
          cases prep
        | ok core =>
          have eligible := eligibility.1 _ core ready eligRan
          have prep := eligible.2.2
          rw [prepare_pending, prepared] at prep
          cases prep
          have typing := IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0
          cases typeRan : (registry (production profile)).typing.run
              (CoreInput.ofPrepared input.project (.zero p) rfl) with
          | ok typed =>
            obtain ⟨⟨-, -, -, v, view, body⟩, same⟩ := typing.1 _ typed eligible.1 typeRan
            change _ = typed at same
            subst same
            cases AdmissionView.unique view represents
            obtain ⟨_, ok⟩ := (ConcreteSpec.checkProgramWith_iff .runtime _).mpr
              ⟨(ConcreteSpec.checkDecls_iff _).mp rfl, body⟩
            change ConcreteSpec.checkProgramWith .runtime (AdmissionView.zero p).program = _ at refused
            rw [ok] at refused
            cases refused
          | error e =>
            have clause := typing.2 _ e eligible.1 typeRan
            change if slice0 = slice0 then ∃ cause, _ ∧
              (CoreInput.ofPrepared input.project (.zero p) rfl : CoreInput (sliceLanguage slice0)).StaticRefuses
                cause ∧ e = .admission (.refused cause)
              else e = .invalidInput ⟨``CoreInput.slice, 1⟩ at clause
            split at clause
            case isFalse differ => exact (differ rfl).elim
            obtain ⟨cause, -, refuses, rfl⟩ := clause
            obtain ⟨reason, checked, rendered⟩ := refused_view (route := .unchecked) refuses
            refine ⟨.stage (.admission (.refused cause)), cause, ?_, rfl, sameRule checked rendered⟩
            rw [run_eq, lexed]
            change ((parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream).mapError
              Failure.parse >>= _ = _
            rw [parsed]
            simp only [mapError_ok, ok_bind, afterParse, elaborated, eligRan, typeRan]
            rfl
    · exact .inr (run_of_digitLimit route limited)

/-- A source the production run accepts on a route is forbidden under no rule there. -/
theorem not_forbids_of_ok {profile : Profile} {route : Route} {input : Source}
    {output : BackendOutput profile} (ran : run (production profile) route input = .ok output)
    {rule : RuleId} : ¬Forbids route input rule := fun forbidden => by
  rcases refusal_complete (profile := profile) forbidden with ⟨f, -, refused, -⟩ | ⟨_, _, refused, -⟩ <;>
  · rw [ran] at refused
    cases refused

/-- Every parser-stage verdict is on a slice-0 input whose lexical tokens have no slice-0
derivation. -/
private theorem parseForbids_no_slice0 {input : Source} {rule : RuleId} (forbidden : ParseForbids input rule) :
    input.slice = slice0 ∧ ∃ toks : List SurfaceToken, LexesTo input (toks.map toSurface0Token) ∧
      ¬ ∃ tree steps, Derives grammar slice0 grammar.start toks tree steps := by
  cases forbidden with
  | malformed slice lexes none =>
    exact ⟨slice, _, lexes, fun ⟨tree, steps, derived⟩ => none ⟨tree, slice0, steps, derived⟩⟩
  | outsideProduction slice lexes trace first | nonDecimal slice lexes trace first =>
    exact ⟨slice, _, lexes, no_slice0_of_trace trace first⟩

open Frontend.GrammarTransport in
/-- **Parser-stage acceptance.** A source whose token stream from the registered lexer the
registered slice-0 parser accepts is forbidden by the parser stage of the specification under no
rule: the parser's acceptance is a slice-0 derivation of the lexical tokens, and every
`ParseForbids` verdict excludes one. -/
theorem not_parseForbids_of_parsed {input : Source} {stream : TokenStream}
    {ast : Parsed (grammar.value grammar.start)} (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsed : (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream = .ok ast)
    {rule : RuleId} : ¬ ParseForbids input rule := fun forbidden => by
  obtain ⟨slice, toks, lexes, none0⟩ := parseForbids_no_slice0 forbidden
  obtain ⟨tree, program, rfl, ⟨steps, derived⟩, -⟩ := parsed_program slice
    (Concrete.Lex.Bridge.lexStream_lexes lexed) ((parserEntry_run_eq_ok_iff _ _ stream _).mp parsed)
  rcases registered_tokens lexes with ⟨stream', lexed', same⟩ | ⟨_, _, limited⟩
  · rw [lexed] at lexed'
    cases lexed'
    obtain ⟨tree', steps', moved⟩ := derives_transport derived same.symm
    exact none0 ⟨tree', steps', moved⟩
  · rw [lexed] at limited
    cases limited

/-- A source the parser stage forbids has no slice-0 program. -/
private theorem parse_excludes_parsed {input : Source} {rule : RuleId}
    {toks : List ConcreteSpec.Surface0.Token} {program : ConcreteSpec.Surface0.Program}
    (forbidden : ParseForbids input rule) (spec : LexesTo input toks)
    (parsed : Slice0Rules.Parsed (toks, program)) : False := by
  obtain ⟨-, toks', lexes, none0⟩ := parseForbids_no_slice0 forbidden
  cases lexesTo_unique spec lexes
  obtain ⟨_, steps, derived, -⟩ := (earlyGrammar_slice0_equiv toks' _).mpr parsed
  exact none0 ⟨_, steps, derived⟩

/-- A source the parser stage of the specification forbids is forbidden under that rule alone:
the lexical rule presupposes no lexical derivation, and a surface rule a slice-0 derivation. -/
theorem forbids_of_parse_unique {route : Route} {input : Source} {rule rule' : RuleId}
    (forbidden : ParseForbids input rule) (forbidden' : Forbids route input rule') : rule' = rule := by
  obtain ⟨-, toks, lexes, none0⟩ := parseForbids_no_slice0 forbidden
  cases forbidden' with
  | lexical _ found noDerivation => exact (noDerivation (lexed_of_lexesTo found lexes)).elim
  | parse parseForbidden => exact parse_forbids_unique parseForbidden forbidden
  | surface _ spec specParsed _ | core _ spec specParsed _ _ =>
    exact (parse_excludes_parsed forbidden spec specParsed).elim

/-- The payload-level slice-0 grammar derives at most one program from a token list (the decoder
specification `earlyGrammar_slice0_equiv` and `derives_unique` of the checked LL(1) table). -/
private theorem parsed_unique {toks : List ConcreteSpec.Surface0.Token}
    {program program' : ConcreteSpec.Surface0.Program} (parsed : Slice0Rules.Parsed (toks, program))
    (parsed' : Slice0Rules.Parsed (toks, program')) : program = program' := by
  obtain ⟨lifted, rfl⟩ := Frontend.GrammarTransport.lift_tokens toks
  obtain ⟨tree, steps, derived, decoded⟩ := (earlyGrammar_slice0_equiv lifted _).mpr parsed
  obtain ⟨tree', steps', derived', decoded'⟩ := (earlyGrammar_slice0_equiv lifted _).mpr parsed'
  obtain ⟨same, -⟩ := derives_unique (sliceParser slice0).table derived derived'
  cases same
  rw [decoded] at decoded'
  exact Option.some.inj decoded'

/-- **On a fixed route, the specification forbids a source under at most one rule** (the two routes
can forbid it under different rules): stage order, the parser stage's
first out-of-slice event, and the surface stage's first violation in source order fix it. -/
theorem forbids_unique {route : Route} {input : Source} {rule rule' : RuleId}
    (forbidden : Forbids route input rule) (forbidden' : Forbids route input rule') : rule = rule' := by
  cases forbidden with
  | parse parseForbidden => exact (forbids_of_parse_unique parseForbidden forbidden').symm
  | lexical slice found noDerivation =>
    cases forbidden' with
    | lexical => rfl
    | parse parseForbidden' =>
      exact forbids_of_parse_unique (route := route) parseForbidden' (.lexical slice found noDerivation)
    | surface _ spec _ _ | core _ spec _ _ _ => exact (noDerivation (lexed_of_lexesTo found spec)).elim
  | surface slice spec parsed first =>
    cases forbidden' with
    | lexical _ found noDerivation => exact (noDerivation (lexed_of_lexesTo found spec)).elim
    | parse parseForbidden' =>
      exact forbids_of_parse_unique (route := route) parseForbidden' (.surface slice spec parsed first)
    | surface _ spec' parsed' first' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      exact (first.unique first').1
    | core _ spec' parsed' prepared _ =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      obtain ⟨_, refused, -⟩ := Frontend.SurfaceRefusals.prepare_first_complete first .admission
      rw [prepared] at refused
      cases refused
  | core slice spec parsed prepared first =>
    cases forbidden' with
    | lexical _ found noDerivation => exact (noDerivation (lexed_of_lexesTo found spec)).elim
    | parse parseForbidden' =>
      exact forbids_of_parse_unique (route := route) parseForbidden' (.core slice spec parsed prepared first)
    | surface _ spec' parsed' first' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      obtain ⟨_, refused, -⟩ := Frontend.SurfaceRefusals.prepare_first_complete first' .admission
      rw [prepared] at refused
      cases refused
    | core _ spec' parsed' prepared' first' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      rw [prepared] at prepared'
      cases prepared'
      exact (Frontend.CoreRefusals.CoreFirst.unique (Frontend.CoreRefusals.slice0Ctx_nil _) first first').1

open Frontend.GrammarTransport in
/-- The first unexpected token depends only on the tokens' lexical projection. -/
private theorem FirstUnexpected.transport {toks toks' : List SurfaceToken} {k : Nat}
    (same : SameProjection toks toks') (first : FirstUnexpected toks k) : FirstUnexpected toks' k := by
  have lengths : toks.length = toks'.length := by simpa using congrArg List.length same
  have move : ∀ n tail, SameProjection (toks.take n ++ tail) (toks'.take n ++ tail) := fun n tail => by
    simp only [SameProjection, List.map_append, List.map_take, show toks.map toSurface0Token = _ from same]
  obtain ⟨bound, ⟨tail, _, _, viable⟩, unexpected⟩ := first
  obtain ⟨_, _, viable'⟩ := derives_transport viable (move k tail)
  refine ⟨lengths ▸ bound, ⟨tail, _, _, viable'⟩, fun inside tail required _ _ derived => ?_⟩
  obtain ⟨_, _, derived'⟩ := derives_transport derived (move (k + 1) tail).symm
  exact unexpected (lengths ▸ inside) tail required _ _ derived'

/-- There is at most one first unexpected token. -/
theorem FirstUnexpected.unique {toks : List SurfaceToken} {k k' : Nat}
    (first : FirstUnexpected toks k) (first' : FirstUnexpected toks k') : k = k' := by
  have earlier : ∀ {k k'}, FirstUnexpected toks k → FirstUnexpected toks k' → ¬ k < k' := by
    rintro k k' ⟨-, -, unexpected⟩ ⟨bound, ⟨tail, tree, steps, viable⟩, -⟩ before
    refine unexpected (Nat.lt_of_lt_of_le before bound) ((toks.take k').drop (k + 1) ++ tail) ⟨Fin.last 21⟩ tree steps ?_
    have shorter : toks.take (k + 1) = (toks.take k').take (k + 1) := by
      rw [List.take_take, Nat.min_eq_left before]
    rw [← List.append_assoc, shorter, List.take_append_drop]
    exact viable
  exact Nat.le_antisymm (Nat.le_of_not_lt (earlier first' first)) (Nat.le_of_not_lt (earlier first first'))

/-- The parser stage's verdict has one location. -/
private theorem parseForbidsAt_unique {input : Source} {rule rule' : RuleId}
    {location location' : FileSpan} (same : rule = rule') (forbidden : ParseForbidsAt input rule location)
    (forbidden' : ParseForbidsAt input rule' location') : location = location' := by
  cases forbidden with
  | malformed _ lexes _ first =>
    cases forbidden' with
    | malformed _ lexes' _ first' =>
      have same := lexesTo_unique lexes lexes'
      rw [(first.transport same).unique first', Frontend.GrammarTransport.SameProjection.span same]
    | outsideProduction | nonDecimal => exact absurd same (by decide)
  | outsideProduction _ lexes trace first =>
    cases forbidden' with
    | outsideProduction _ lexes' trace' first' => rw [first_unique lexes lexes' trace trace' first first']
    | malformed | nonDecimal => exact absurd same (by decide)
  | nonDecimal _ lexes trace first =>
    cases forbidden' with
    | nonDecimal _ lexes' trace' first' => rw [first_unique lexes lexes' trace trace' first first']
    | malformed | outsideProduction => exact absurd same (by decide)

/-- **A verdict has one location.** On a fixed route, the specification forbids a source under at
most one rule (`forbids_unique`) at one location, with an unused local located at the return and a
lexical refusal at the source's one `Concrete.Lex.LexicalStop` (`LexicalStop.unique`). -/
theorem forbidsAt_unique {route : Route} {input : Source} {rule rule' : RuleId}
    {location location' : FileSpan}
    (forbidden : ForbidsAt reportedLocations route input rule location)
    (forbidden' : ForbidsAt reportedLocations route input rule' location') :
    rule = rule' ∧ location = location' := by
  have same := forbids_unique forbidden.forbids forbidden'.forbids
  refine ⟨same, ?_⟩
  cases forbidden with
  | lexical _ found none stop =>
    cases forbidden' with
    | lexical _ _ _ stop' =>
      obtain ⟨file, found, stop⟩ := stop
      obtain ⟨file', found', stop'⟩ := stop'
      cases found.symm.trans found'
      rw [stop.unique stop']
    | parse parseForbidden' => cases parseForbidden' <;> exact absurd same (by decide)
    | surface _ spec | core _ spec | localsUsed _ spec => exact (none (lexed_of_lexesTo found spec)).elim
  | parse parseForbidden =>
    cases forbidden' with
    | lexical => cases parseForbidden <;> exact absurd same (by decide)
    | parse parseForbidden' => exact parseForbidsAt_unique same parseForbidden parseForbidden'
    | surface _ spec parsed _ | core _ spec parsed _ _ _ _ | localsUsed _ spec parsed _ _ _ =>
      exact (parse_excludes_parsed parseForbidden.forbids spec parsed).elim
  | surface _ spec parsed first =>
    cases forbidden' with
    | lexical _ found none _ => exact (none (lexed_of_lexesTo found spec)).elim
    | parse parseForbidden' => exact (parse_excludes_parsed parseForbidden'.forbids spec parsed).elim
    | surface _ spec' parsed' first' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      rw [(first.unique first').2]
    | core _ spec' parsed' prepared _ _ _ | localsUsed _ spec' parsed' prepared _ _ =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      obtain ⟨_, refused, -⟩ := Frontend.SurfaceRefusals.prepare_first_complete first .admission
      rw [prepared] at refused
      cases refused
  | core _ spec parsed prepared first used located =>
    cases forbidden' with
    | lexical _ found none _ => exact (none (lexed_of_lexesTo found spec)).elim
    | parse parseForbidden' => exact (parse_excludes_parsed parseForbidden'.forbids spec parsed).elim
    | surface _ spec' parsed' first' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      obtain ⟨_, refused, -⟩ := Frontend.SurfaceRefusals.prepare_first_complete first' .admission
      rw [prepared] at refused
      cases refused
    | core _ spec' parsed' prepared' first' _ located' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      rw [prepared] at prepared'
      cases prepared'
      rw [(Frontend.CoreRefusals.CoreFirst.unique (Frontend.CoreRefusals.slice0Ctx_nil _) first first').2,
        located'] at located
      rw [Option.some.inj located]
    | localsUsed => exact (used same).elim
  | localsUsed _ spec parsed prepared _ atReturn =>
    cases forbidden' with
    | lexical _ found none _ => exact (none (lexed_of_lexesTo found spec)).elim
    | parse parseForbidden' => exact (parse_excludes_parsed parseForbidden'.forbids spec parsed).elim
    | surface _ spec' parsed' first' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      obtain ⟨_, refused, -⟩ := Frontend.SurfaceRefusals.prepare_first_complete first' .admission
      rw [prepared] at refused
      cases refused
    | core _ _ _ _ _ used _ => exact (used same.symm).elim
    | localsUsed _ spec' parsed' prepared' _ atReturn' =>
      cases lexesTo_unique spec spec'
      cases parsed_unique parsed parsed'
      rw [prepared] at prepared'
      cases prepared'
      rw [show _ = _ from atReturn, show _ = _ from atReturn']

/-- Surface preparation's verdict on the program the registered front end reads from a parse
tree; `none` off the surface form. -/
def preparedTree (ast : Parsed (grammar.value grammar.start)) :
    Option (Except RefusalCause EarlyProgram) :=
  match ast.tree with
  | .inl tree => (Concrete.Elab.surfaceProgram tree).map (SurfacePreparation.prepareSurface0 · .admission)
  | .inr _ => none

/-- When surface preparation refuses the program the registered lexer and parser read from a
slice-0 source, the specification forbids the source under the refusal's rule, at its primary
span. -/
theorem surface_forbids {route : Route} {input : Source} {stream : TokenStream}
    {ast : Parsed (grammar.value grammar.start)} {cause : RefusalCause} (slice : input.slice = slice0)
    (lexed : Concrete.Lex.lexStream input = .ok stream)
    (parsed : (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream = .ok ast)
    (prepared : preparedTree ast = some (.error cause)) :
    ForbidsAt reportedLocations route input cause.rule cause.primary := by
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
    exact prepared_forbids slice (lexesTo_of_lexStream lexed) (parsedTo_iff.mp ⟨tree, parsedTo⟩) prepared'

end Concrete.Driver.Refusals
