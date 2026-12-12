import Concrete.Driver.Bytes
import Concrete.Frontend.Validate

/-!
# Every byte sequence: a result or a located refusal (R-0760)

`BuildBytes.front_total` is the front-end totality theorem R-0760 requires, over every byte
sequence `concrete build` reads (`BuildBytes`: the `SOURCE` argument, the root manifest or its
absence, the source file) and every profile of the production bundle:

* loading either succeeds, or refuses with a refusal that cites a registered rule and a location
  (`Refusal.reference`: path admission's rule at a byte of the argument, a manifest rule at bytes
  of `Concrete.toml`), or is the CLI's one usage refusal of an argument that is admitted but names
  no `.con` file (`notConFile`, which no decided rule covers);
* on a loaded input, the registered lexer either refuses with a lexical cause (`Lexed@2` or
  `WithinLimit@1` at a span of the file), which is its registered refusal judgment, or returns a
  stream with its registered lexical judgment (`Lexes`); the missing-file refusal cannot occur;
* on that stream, the registered parser either returns a tree with its grammar judgment
  (`ParsesWith`), or refuses with a `ParseRefusal` that is its registered refusal judgment, that
  the driver reports as a source refusal citing the refusal's own rule at its own span, and that
  is never the location-validation refusal (`invalidStream`, reported as an internal error). The
  parser never stops without an answer: the registered stage is defined only because the slice
  parser is non-exhausting (`sliceParser_nonExhausted`), so the driver's fallback refusal for an
  exhausted parser (`parseStreamFor`'s `.error none` arm) is unreachable here.

Lean's `panic!` returns `default` and is a pure term, so this theorem alone does not exclude a
panicking fallback inside these functions; the front-end fallback ban
(`ConcreteChecks.FrontendFallback`) checks their compiled constant closure for it.
-/

namespace Concrete.Driver

open ConcreteSpec.Core (SourcePath)
open ConcreteSpec.Core.SourcePathSpan (Project)
open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private theorem manifestText_cited {bytes : ByteArray} {e : ManifestRefusal}
    (h : Project.manifestText bytes = .error e) : e.reference.isSome = true := by
  unfold Project.manifestText at h
  simp only [bind, Except.bind, throw, throwThe, MonadExceptOf.throw, pure, Except.pure] at h
  split at h
  · cases h; rfl
  · split at h <;> cases h; rfl

private theorem manifestDocument_cited {text : String} {e : ManifestRefusal}
    (h : Project.manifestDocument text = .error e) : e.reference.isSome = true := by
  unfold Project.manifestDocument at h
  split at h
  · cases h; rfl
  · cases parsed : ConcreteSpec.Project.Manifest.parse Project.manifestDepthLimit text with
    | ok _ => rw [parsed] at h; cases h
    | error err => rw [parsed] at h; cases h; cases err <;> rfl

private theorem schema_cited (err : ConcreteSpec.Project.Manifest.SchemaError) :
    (ManifestRefusal.schema err).reference.isSome = true := by
  cases err <;> rfl

private theorem decodeManifest_cited {bytes : ByteArray} {e : ManifestRefusal}
    (h : Project.decodeManifest bytes = .error e) : e.reference.isSome = true := by
  unfold Project.decodeManifest at h
  cases text : Project.manifestText bytes with
  | error e' =>
    rw [text] at h; cases h; exact manifestText_cited text
  | ok t =>
    rw [text] at h
    simp only [bind, Except.bind] at h
    cases doc : Project.manifestDocument t with
    | error e' => rw [doc] at h; cases h; exact manifestDocument_cited doc
    | ok d =>
      rw [doc] at h
      cases pin : ConcreteSpec.Project.Manifest.pin? d with
      | error err => simp only [pin, Except.mapError] at h; cases h; exact schema_cited err
      | ok p =>
        simp only [pin, Except.mapError] at h
        cases selected : ConcreteSpec.Project.selectLanguage ConcreteSpec.Project.supportedLanguage
            (.project (p.map ConcreteSpec.Project.Manifest.Pin.version)) with
        | error _ => simp [selected] at h; subst h; rfl
        | ok version =>
          simp only [selected] at h
          cases p with
          | none => simp [throw, throwThe, MonadExceptOf.throw] at h; subst h; rfl
          | some accepted =>
            cases schemaOf : ConcreteSpec.Project.Manifest.schemaOf? version with
            | none => simp [schemaOf, throw, throwThe, MonadExceptOf.throw] at h; subst h; rfl
            | some schema =>
              cases settled : schema accepted d with
              | error err => simp [schemaOf, settled] at h; subst h; exact schema_cited err
              | ok _ => simp [schemaOf, settled, pure, Except.pure] at h

/-- Every refusal manifest resolution gives cites a registered rule: only reading the file, which
`Project.resolve` does not do, gives the uncited `read`. -/
theorem resolve_error_cited {manifest : Option ByteArray} {e : ManifestRefusal}
    (h : Project.resolve manifest = .error e) : e.reference.isSome = true := by
  cases manifest with
  | none =>
    simp only [Project.resolve, Except.mapError, bind, Except.bind] at h
    cases selected : ConcreteSpec.Project.selectLanguage ConcreteSpec.Project.supportedLanguage
      ConcreteSpec.Project.LanguageSelection.standalone <;>
      simp [selected, pure, Except.pure] at h
    subst h; rfl
  | some bytes =>
    simp only [Project.resolve, bind, Except.bind] at h
    split at h
    · cases h; exact decodeManifest_cited (by assumption)
    · split at h
      · cases h
      · cases h; rfl

/-- A loaded input's stage source names its file. -/
theorem stageSource_wf (input : Stages.Input) : Source.WF input.stageSource := by
  change (input.project.fileAt input.fileId).isSome = true
  rw [input.loaded]; rfl

/-- A lexer refusal of a source whose file exists is a lexical cause: the registered refusal
judgment (`LexRefuses`) names the scanner's refusal, and the scanner refuses only lexically
(`Concrete.Lex.lexLossless_failure`). -/
theorem lexRefuses_lexical {source : Source} {e : LexRefusal}
    (wf : Source.WF source) (h : LexRefuses source e) :
    ∃ issue span, e = .source (.lexical issue span) := by
  unfold LexRefuses at h
  change (source.project.fileAt source.entryFile).isSome = true at wf
  cases file : source.project.fileAt source.entryFile with
  | none => rw [file] at wf; cases wf
  | some f =>
    rw [file] at h
    cases e with
    | missingFile _ => exact h.elim
    | source cause =>
      have scanner := Concrete.Lex.lexLossless_failure h
      cases cause with
      | lexical issue span => exact ⟨issue, span, rfl⟩
      | parser => exact scanner.elim
      | surface => exact scanner.elim
      | core => exact scanner.elim

/-- **Every byte sequence gives a result or a located refusal.** For every profile of the
production bundle and all bytes `concrete build` reads: loading refuses with a refusal citing a
registered rule and location (or the `.con` usage refusal), or it loads an input whose registered
lexer refuses with a lexical cause that is its refusal judgment, or lexes it with its lexical
judgment into a stream that the registered parser either parses with its grammar judgment or
refuses with its refusal judgment, reported as a source refusal citing the refusal's rule at its
span. -/
theorem BuildBytes.front_total (profile : Profile) (bytes : BuildBytes) :
    (∃ refusal, bytes.load = .error refusal ∧
      (refusal = notConFile ∨ refusal.reference.isSome = true)) ∨
    ∃ loaded, bytes.load = .ok loaded ∧
      ((∃ issue span,
          (registry (production profile)).lexer.run loaded.input.stageSource =
            .error (.source (.lexical issue span)) ∧
          (registry (production profile)).lexer.refusal loaded.input.stageSource
            (.source (.lexical issue span))) ∨
       ∃ stream, (registry (production profile)).lexer.run loaded.input.stageSource = .ok stream ∧
         Lexes loaded.input.stageSource stream ∧
         ((∃ ast, (registry (production profile)).parser.run stream = .ok ast ∧
             ParsesWith (sliceParser slice0) stream.parserView ast) ∨
          ∃ refusal cause, (registry (production profile)).parser.run stream = .error refusal ∧
             (registry (production profile)).parser.refusal stream refusal ∧
             RefusalCause.ofParseRefusal? refusal = some cause ∧
             Refusal.ofParseRefusal refusal = .source cause ∧
             cause.citation = refusal.registeredRule ∧ cause.primary = refusal.span)) := by
  cases loaded : bytes.load with
  | error refusal =>
    refine .inl ⟨refusal, rfl, ?_⟩
    unfold BuildBytes.load at loaded
    cases admitted : admitArgument bytes.path with
    | error e =>
      rw [admitted] at loaded; cases loaded
      unfold admitArgument at admitted
      cases parsed : SourcePath.parse (.ofBytes bytes.path.data.toList) with
      | error f =>
        simp [parsed, Except.mapError, bind, Except.bind] at admitted
        subst admitted; exact .inr rfl
      | ok p =>
        simp only [parsed, Except.mapError, bind, Except.bind] at admitted
        cases con : conFile p
        · simp [con, throw, throwThe, MonadExceptOf.throw] at admitted
          subst admitted; exact .inl rfl
        · simp [con, pure, Except.pure] at admitted
    | ok path =>
      rw [admitted] at loaded
      cases resolved : (Project.resolve bytes.manifest).mapError Refusal.manifest with
      | error e =>
        rw [resolved] at loaded; cases loaded
        cases r : Project.resolve bytes.manifest with
        | error m =>
          rw [r] at resolved; cases resolved
          refine .inr ?_
          change (m.reference.map _).isSome = true
          rw [Option.isSome_map]; exact resolve_error_cited r
        | ok _ => rw [r] at resolved; cases resolved
      | ok resolution =>
        rw [resolved] at loaded
        dsimp only at loaded
        cases input : Stages.Input.ofPath path bytes.source with
        | ok _ => rw [input] at loaded; cases loaded
        | error e =>
          unfold Stages.Input.ofPath Stages.Input.resolve at input
          split at input
          · rename_i missing; cases missing
          · cases input
  | ok loaded' =>
    refine .inr ⟨loaded', rfl, ?_⟩
    let source := loaded'.input.stageSource
    have wf : Source.WF source := stageSource_wf loaded'.input
    have lexer := (Frontend.Validate.lexer_sound (production profile) rfl).1
    have parser := (Frontend.Validate.parser_sound (production profile)).1
    cases lexed : (registry (production profile)).lexer.run source with
    | error e =>
      have refused := lexer.2 source e ⟨wf, rfl⟩ lexed
      obtain ⟨issue, span, rfl⟩ := lexRefuses_lexical wf refused
      exact .inl ⟨issue, span, rfl, refused⟩
    | ok stream =>
      have lexes : Lexes source stream := Concrete.Lex.Bridge.lexStream_lexes lexed
      have ready : (registry (production profile)).parser.inputInvariant stream :=
        ⟨lexes.2.1, Lexes.tokensOrdered lexes, lexes.1 ▸ rfl⟩
      refine .inr ⟨stream, rfl, lexes, ?_⟩
      cases parsed : (registry (production profile)).parser.run stream with
      | ok ast =>
        exact .inl ⟨ast, rfl, ((parser.1 stream ast ready parsed).2).2.1⟩
      | error refusal =>
        have refused := parser.2 stream refusal ready parsed
        obtain ⟨_, _, parity⟩ := Parse.driver_registry_parse_parity source rfl
        obtain ⟨_, _, driverOf, cause, ofCause, driver, cited, spanned⟩ :=
          parity stream refusal lexed refused.1
        have reported : Refusal.ofParseRefusal refusal = .source cause :=
          Except.error.inj (driverOf.symm.trans driver)
        exact .inr ⟨refusal, cause, rfl, refused, ofCause, reported, cited, spanned⟩


/-! ## The sealed table verifier's two `!` accesses (R-0760)

The sealed table verifier (`ConcreteSpec/Spec/TableVerifier.lean`) reads `groups[a]!` in
`factChecks`, for each fact address `a`, and `groups[n]!` in `Layout.cellChecks`, for each
nonterminal `n`. The registered parser's table verification runs both, so their compiled calls of
`Array.get!InternalBorrowed` are reachable from the parser. These theorems prove both indices in
bounds for every layout and every rule or row list: each definition equals the same value with the
bounds-checked access, so neither `!` takes its fallback. The front-end fallback ban
(`ConcreteChecks.FrontendFallback.boundedAccesses`) admits exactly those calls by citing
`factChecks_checked` and `cellChecks_checked`. -/

theorem groupByAddress_size {α : Type} (key : α → Nat) (size : Nat) (items : List α) :
    (ConcreteSpec.GrammarVerification.groupByAddress key size items).size = size := by
  unfold ConcreteSpec.GrammarVerification.groupByAddress
  suffices ∀ (bins : Array (List α)),
      (items.foldl (fun bins item => bins.modify (key item) (item :: ·)) bins).size = bins.size by
    simpa using this (Array.replicate size [])
  induction items with
  | nil => intro; rfl
  | cons x xs ih => intro bins; simp [List.foldl, ih]

theorem factAddress_lt_scratch {l : ConcreteSpec.GrammarVerification.Layout} {a : Nat}
    (h : a ∈ l.factAddresses) : a < l.scratch := by
  simp only [ConcreteSpec.GrammarVerification.Layout.factAddresses, List.mem_map,
    List.mem_range] at h
  omega

open ConcreteSpec.GrammarVerification in
/-- `factChecks` with its `groups[a]!` replaced by the access at the proved bound. -/
theorem factChecks_checked (l : ConcreteSpec.GrammarVerification.Layout) (rules : Array Clause) :
    factChecks l rules = rules.map Clause.closedTest ++
      (l.factAddresses.attach.map fun ⟨a, h⟩ => (Test.positive a).implies (Test.any
        (((groupByAddress Rule.head l.scratch rules.toList)[a]'(by
          rw [groupByAddress_size]; exact factAddress_lt_scratch h)).map
            Clause.justification))).toArray := by
  simp only [factChecks]
  congr 1
  simp only [List.map_toArray]
  congr 1
  rw [← List.attach_map_val]
  congr 1
  funext ⟨a, h⟩
  rw [getElem!_pos]

open ConcreteSpec.GrammarVerification in
/-- `Layout.cellChecks` with its `groups[n]!` replaced by the access at the proved bound. -/
theorem cellChecks_checked (l : ConcreteSpec.GrammarVerification.Layout) (rows : List Row) :
    l.cellChecks rows = (List.range l.n).attach.flatMap fun ⟨n, h⟩ =>
      (List.range l.c).flatMap fun col =>
        let sameLhs := (groupByAddress Row.lhs l.n rows)[n]'(by
          rw [groupByAddress_size]; exact List.mem_range.mp h)
        let cell := l.cell n col
        ((Test.positive cell).implies (Test.any (sameLhs.map (l.prediction · col)))) ::
          sameLhs.map fun r => (l.prediction r col).implies (.word cell (r.index+1).toUInt64) := by
  simp only [Layout.cellChecks]
  conv => lhs; rw [← List.attach_map_subtype_val (List.range l.n), List.flatMap_map]
  congr 1
  funext ⟨n, h⟩
  rw [getElem!_pos]

end Concrete.Driver
