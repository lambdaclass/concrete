import ConcreteSpec.Proofs.SliceGrammar

/-!
# Grammar derivations depend only on the lexical projection of their tokens

The shared recognition grammar reads a token's terminal kind, its required slice and its span.
All three are determined by the token's `Surface0` projection (`toSurface0Token`), which forgets
only the decoded payloads of string, byte and label literals. So a derivation, and a derivation
trace with its exact slice events, over one token list transports to any token list with the same
projection (`derives_transport`, `derivesTrace_transport`).

This lets the specification state the parser stage over the lexical relation's token list
(`Surface0.Lexes`), independently of the registered lexer's payload representation.
-/

namespace Concrete.Frontend.GrammarTransport

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.GrammarData (ProductionId)

/-- Two tokens have the same lexical projection. -/
abbrev Similar (token token' : SurfaceToken) : Prop := toSurface0Token token = toSurface0Token token'

private theorem toSurfaceSpan_inj {span span' : FileSpan} (h : toSurfaceSpan span = toSurfaceSpan span') :
    span = span' := by
  cases span
  cases span'
  injection h with start stop line column file
  subst start stop line column file
  rfl

/-- Similar tokens agree on everything the grammar reads. -/
theorem Similar.read {token token' : SurfaceToken} (h : Similar token token') :
    token.span = token'.span ∧ token.value.kind = token'.value.kind ∧
      (∀ {count} (g : SharedGrammar count), g.required token.value = g.required token'.value) ∧
      ∀ prodId, tokenUnsupportedCause prodId token.value = tokenUnsupportedCause prodId token'.value := by
  obtain ⟨span, value⟩ := token
  obtain ⟨span', value'⟩ := token'
  have hv : toSurface0TokenValue value = toSurface0TokenValue value' :=
    congrArg ConcreteSpec.Surface0.Token.value h
  have hs : toSurfaceSpan span = toSurfaceSpan span' := congrArg ConcreteSpec.Surface0.Token.span h
  refine ⟨toSurfaceSpan_inj hs, ?_⟩
  cases value <;> cases value' <;>
    simp only [toSurface0TokenValue, reduceCtorEq, ConcreteSpec.Surface0.TokenValue.fixed.injEq,
      ConcreteSpec.Surface0.TokenValue.name.injEq, ConcreteSpec.Surface0.TokenValue.integer.injEq] at hv
  all_goals first
    | (subst_vars; exact ⟨rfl, fun _ => rfl, fun _ => rfl⟩)
    | (obtain ⟨rfl, rfl, rfl⟩ := hv; exact ⟨rfl, fun _ => rfl, fun _ => rfl⟩)
    | (rename_i plain; subst hv; cases plain)
    | (rename_i plain; subst hv; simp [Terminal.HasPayload] at plain)
    | exact ⟨rfl, fun _ => rfl, fun _ => rfl⟩

/-- Two token lists have the same lexical projection. -/
abbrev SameProjection (toks toks' : List SurfaceToken) : Prop :=
  toks.map toSurface0Token = toks'.map toSurface0Token

private theorem SameProjection.split {head tail toks' : List SurfaceToken}
    (h : SameProjection (head ++ tail) toks') :
    ∃ head' tail', toks' = head' ++ tail' ∧ SameProjection head head' ∧ SameProjection tail tail' := by
  unfold SameProjection at h
  rw [List.map_append] at h
  obtain ⟨head', tail', rfl, hh, ht⟩ := List.map_eq_append_iff.mp h.symm
  exact ⟨head', tail', rfl, hh.symm, ht.symm⟩

private theorem SameProjection.cons {token : SurfaceToken} {toks toks' : List SurfaceToken}
    (h : SameProjection (token :: toks) toks') :
    ∃ token' rest', toks' = token' :: rest' ∧ Similar token token' ∧ SameProjection toks rest' := by
  cases toks' with
  | nil => cases h
  | cons token' rest' =>
    simp only [SameProjection, List.map_cons, List.cons.injEq] at h
    exact ⟨token', rest', rfl, h.1, h.2⟩

private theorem SameProjection.nil {toks' : List SurfaceToken} (h : SameProjection [] toks') :
    toks' = [] := by
  cases toks' with
  | nil => rfl
  | cons _ _ => cases h

private theorem SameProjection.length {toks toks' : List SurfaceToken} (h : SameProjection toks toks') :
    toks.length = toks'.length := by
  simpa using congrArg List.length h

/-- A token list's first span is determined by its projection. -/
private theorem SameProjection.headSpan {toks toks' : List SurfaceToken} (h : SameProjection toks toks') :
    toks.head?.map Located.span = toks'.head?.map Located.span := by
  cases toks with
  | nil => rw [h.nil.symm]
  | cons token rest =>
    obtain ⟨token', rest', rfl, similar, -⟩ := h.cons
    simp [similar.read.1]

/-- Every token's span is determined by the list's projection. -/
theorem SameProjection.span {toks toks' : List SurfaceToken} (h : SameProjection toks toks') (k : Nat) :
    toks[k]?.map Located.span = toks'[k]?.map Located.span := by
  have dropped : SameProjection (toks.drop k) (toks'.drop k) := by
    simp only [SameProjection, List.map_drop, show toks.map toSurface0Token = _ from h]
  simpa only [List.head?_drop] using dropped.headSpan

/-- **Derivation transport.** A derivation over one token list gives a derivation over any token
list with the same lexical projection. -/
theorem derives_transport {count : Nat} {g : SharedGrammar count} {slice : Slice} {n : Fin count}
    {toks : List SurfaceToken} {value : g.value n} {steps : Nat}
    (h : Derives g slice n toks value steps) {toks' : List SurfaceToken}
    (same : SameProjection toks toks') : ∃ value' steps', Derives g slice n toks' value' steps' :=
  Derives.rec
    (motive_1 := fun n toks _ _ _ => ∀ toks', SameProjection toks toks' →
      ∃ value' steps', Derives g slice n toks' value' steps')
    (motive_2 := fun rhs toks _ _ _ => ∀ toks', SameProjection toks toks' →
      ∃ args' steps', DerivesArgs g slice rhs toks' args' steps')
    (fun p _ _ _ member first _ ih toks' same => by
      obtain ⟨args', steps', derived⟩ := ih toks' same
      exact ⟨_, _, .apply p toks' args' member first derived⟩)
    (fun toks' same => by
      rw [same.nil]
      exact ⟨(), 0, .nil⟩)
    (fun {_ token _ _ _ _} kind required _ ih toks' same => by
      obtain ⟨token', rest', rfl, similar, sameRest⟩ := same.cons
      obtain ⟨-, sameKind, sameRequired, -⟩ := similar.read
      obtain ⟨args', steps', derived⟩ := ih rest' sameRest
      exact ⟨(token', args'), _, .token (sameKind ▸ kind) (sameRequired g ▸ required) derived⟩)
    (fun _ _ ihHead ihTail toks' same => by
      obtain ⟨head', tail', rfl, sameHead, sameTail⟩ := same.split
      obtain ⟨value', left', derivedHead⟩ := ihHead head' sameHead
      obtain ⟨args', right', derivedTail⟩ := ihTail tail' sameTail
      exact ⟨(value', args'), _, .child derivedHead derivedTail⟩)
    h toks' same

/-- **Trace transport.** A derivation trace over one token list, with its unconsumed suffix,
gives a trace with exactly the same slice events over any token lists with the same lexical
projections. -/
theorem derivesTrace_transport {count : Nat} {g : SharedGrammar count} {slice : Slice}
    {eof : FileSpan} {n : Fin count} {pos : Nat} {toks rest : List SurfaceToken} {value : g.value n}
    {steps : Nat} {events : List SliceEvent}
    (h : DerivesTrace g slice eof n pos toks rest value steps events) {toks' rest' : List SurfaceToken}
    (same : SameProjection toks toks') (sameRest : SameProjection rest rest') :
    ∃ value' steps', DerivesTrace g slice eof n pos toks' rest' value' steps' events :=
  DerivesTrace.rec
    (motive_1 := fun n pos toks rest _ _ events _ => ∀ toks' rest', SameProjection toks toks' →
      SameProjection rest rest' → ∃ value' steps', DerivesTrace g slice eof n pos toks' rest' value' steps' events)
    (motive_2 := fun prodId rhs pos toks rest _ _ events _ => ∀ toks' rest',
      SameProjection toks toks' → SameProjection rest rest' →
      ∃ args' steps', DerivesArgsTrace g slice eof prodId rhs pos toks' rest' args' steps' events)
    (fun p pos toks rest _ _ _ member first _ ih toks' rest' same sameRest => by
      obtain ⟨args', steps', traced⟩ := ih toks' rest' same sameRest
      have lookahead : (toks ++ rest).head?.map Located.span = (toks' ++ rest').head?.map Located.span :=
        SameProjection.headSpan (by simp only [SameProjection, List.map_append, same, sameRest])
      rw [lookahead]
      exact ⟨_, _, .apply p pos toks' rest' args' member first traced⟩)
    (fun prodId pos _ toks' rest' same _ => by
      rw [same.nil]
      exact ⟨(), 0, .nil prodId pos rest'⟩)
    (fun {prodId _ token _ pos _ _ _ _ _} kind required _ ih toks' rest' same sameRest => by
      obtain ⟨token', tail', rfl, similar, sameTail⟩ := same.cons
      obtain ⟨sameSpan, sameKind, sameRequired, sameCause⟩ := similar.read
      obtain ⟨args', steps', traced⟩ := ih tail' rest' sameTail sameRest
      rw [sameSpan, sameRequired g, sameCause prodId]
      exact ⟨(token', args'), _, .token (sameKind ▸ kind) (sameRequired g ▸ required) traced⟩)
    (fun {_ _ _ pos head tail rest _ _ _ _ _ _} _ _ ihHead ihTail toks' rest' same sameRest => by
      obtain ⟨head', tail', rfl, sameHead, sameTail⟩ := same.split
      obtain ⟨value', left', tracedHead⟩ := ihHead head' (tail' ++ rest') sameHead
        (by simp only [SameProjection, List.map_append, sameTail, sameRest])
      obtain ⟨args', right', tracedTail⟩ := ihTail tail' rest' sameTail sameRest
      rw [sameHead.length] at tracedTail
      exact ⟨(value', args'), _, .child tracedHead tracedTail⟩)
    h toks' rest' same sameRest

/-- Every lexical token is the projection of a grammar token: the projection forgets only literal
payloads, so any payload lifts it. -/
theorem toSurface0Token_surjective (token : ConcreteSpec.Surface0.Token) :
    ∃ lifted : SurfaceToken, toSurface0Token lifted = token := by
  obtain ⟨value, ⟨start, stop, line, column, fileId⟩⟩ := token
  let span : FileSpan := ⟨fileId, start, stop, line, column⟩
  cases value with
  | name text => exact ⟨{ value := .name text, span }, rfl⟩
  | integer value radix suffix => exact ⟨{ value := .integer value radix suffix, span }, rfl⟩
  | fixed kind plain =>
    by_cases string : kind = .stringLiteral
    · subst string; exact ⟨{ value := .stringLiteral [], span }, rfl⟩
    by_cases byte : kind = .byteLiteral
    · subst byte; exact ⟨{ value := .byteLiteral 0, span }, rfl⟩
    by_cases label : kind = .label
    · subst label; exact ⟨{ value := .label ⟨""⟩, span }, rfl⟩
    have payload : Terminal.HasPayload kind = false := by
      obtain ⟨notIdent, notInteger⟩ := plain
      cases kind <;> first | rfl | contradiction
    exact ⟨{ value := .fixed kind payload, span }, rfl⟩

/-- Every lexical token list is the projection of a grammar token list. -/
theorem lift_tokens (toks : List ConcreteSpec.Surface0.Token) :
    ∃ lifted : List SurfaceToken, lifted.map toSurface0Token = toks := by
  induction toks with
  | nil => exact ⟨[], rfl⟩
  | cons token rest ih =>
    obtain ⟨head, same⟩ := toSurface0Token_surjective token
    obtain ⟨tail, sameTail⟩ := ih
    exact ⟨head :: tail, by rw [List.map_cons, same, sameTail]⟩

end Concrete.Frontend.GrammarTransport
