import Concrete.Lex
import Concrete.Refusal

/-!
# The delimiter-nesting resource limit of `concrete build`

The registered parser (`ConcreteSpec.StageGrammarCore.parseSymbol`, sealed) descends once per open
delimiter, so its stack grows with the source's delimiter nesting. Under the 8 MiB stack the CLI
runs with, `return ((…(1)…));` built at 600,000 levels and aborted with a stack overflow (exit 134)
at 900,000 (audit 2026-12-11, B6). `concrete build` therefore measures the delimiter nesting of the
lexed token stream before the parser runs (`Driver.selectBuild`). It refuses a source nested
deeper than `nestingLimit` as a resource refusal under `Slice0Rules.WithinLimit@1` (`RESOURCE`,
exit 2), the rule and class of the lexer's digit limit. The refusal cites the first open delimiter
past the limit. The scan is tail recursive, so it runs in constant stack.

A source the lexer refuses is not measured. Its lexical refusal is the registered chain's, and the
parser never runs on it. The limit preempts the parser's and the later stages' refusals, as the
digit limit does: a source nested past the limit is refused for its nesting whatever else it
contains. The registered chain itself (`Driver.build`) is unchanged; the limit is a precondition
`concrete build` checks before running it.

The depth after a token counts the `(` and `{` before it, through it, that are not yet closed. A
closing delimiter at depth 0 leaves 0 (the parser refuses it). `firstOverLimit_eq_none_iff` states
the scan's meaning: it finds nothing exactly when every depth reached satisfies `WithinLimit`
against the limit.
-/

namespace Concrete.Driver

open ConcreteSpec.StageInterface (Located TokenValue Terminal FileSpan Source)
open ConcreteSpec.Core.Slice0Rules (WithinLimit)

/-- The inclusive nesting limit: open delimiters may nest at most 256 deep. -/
def nestingLimit : Nat := 256

/-- The nesting depth after one token. -/
def nestingStep (depth : Nat) (kind : Terminal) : Nat :=
  match kind with
  | .lparen | .lbrace => depth + 1
  | .rparen | .rbrace => depth - 1
  | _ => depth

/-- The first token after which the depth exceeds `limit`, scanning from `depth`. -/
def firstOverLimit (limit : Nat) : List (Located TokenValue) → Nat → Option FileSpan
  | [], _ => none
  | token :: rest, depth =>
    let next := nestingStep depth token.value.kind
    if limit < next then some token.span else firstOverLimit limit rest next

/-- `WithinLimit` by its definition, proved by `Iff.rfl` so that this module realizes none of the
rule's equation lemmas (their owner is `ConcreteSpec.Spec.Slice0Rules`; `import_fidelity.sh`). -/
private theorem withinLimit_iff (measured limit : Nat) :
    WithinLimit (measured, limit) ↔ measured ≤ limit := Iff.rfl

private theorem start_mem_scanl (f : Nat → Terminal → Nat) (start : Nat) :
    ∀ kinds : List Terminal, start ∈ kinds.scanl f start
  | [] => by simp
  | _ :: _ => by simp [List.scanl_cons]

/-- The scan finds nothing exactly when every depth it reaches is within the limit. -/
theorem firstOverLimit_eq_none_iff (limit : Nat) :
    ∀ (tokens : List (Located TokenValue)) (depth : Nat), depth ≤ limit →
      (firstOverLimit limit tokens depth = none ↔
        ∀ reached ∈ (tokens.map (·.value.kind)).scanl nestingStep depth,
          WithinLimit (reached, limit))
  | [], depth, within => by
    simp [firstOverLimit, withinLimit_iff, within]
  | token :: rest, depth, within => by
    have tail := firstOverLimit_eq_none_iff limit rest (nestingStep depth token.value.kind)
    simp only [firstOverLimit, List.map_cons, List.scanl_cons, List.mem_cons, forall_eq_or_imp]
    by_cases over : limit < nestingStep depth token.value.kind
    · simp only [over, ite_true, reduceCtorEq, false_iff, not_and]
      intro _ all
      have := all _ (start_mem_scanl _ _ _)
      simp only [withinLimit_iff] at this
      omega
    · simp only [over, ite_false]
      rw [tail (by omega)]
      simp only [withinLimit_iff] at ⊢
      exact ⟨fun h => ⟨within, h⟩, fun h => h.2⟩

/-- A span the scan reports is the span of one of the scanned tokens. -/
theorem firstOverLimit_mem (limit : Nat) :
    ∀ (tokens : List (Located TokenValue)) (depth : Nat) (span : FileSpan),
      firstOverLimit limit tokens depth = some span → ∃ token ∈ tokens, token.span = span
  | [], _, _, h => by simp [firstOverLimit] at h
  | token :: rest, depth, span, h => by
    simp only [firstOverLimit] at h
    by_cases over : limit < nestingStep depth token.value.kind
    · rw [ite_eq_left over] at h
      cases h
      exact ⟨token, List.mem_cons_self, rfl⟩
    · rw [ite_eq_right over] at h
      obtain ⟨found, member, same⟩ := firstOverLimit_mem limit rest _ span h
      exact ⟨found, List.mem_cons_of_mem _ member, same⟩

/-- The nesting refusal of a source: `none` if the lexer refuses it (the registered chain reports
that refusal) or if its nesting stays within `nestingLimit`. -/
def nestingRefusal (input : Source) : Option Refusal :=
  match Lex.lexStream input with
  | .error _ => none
  | .ok stream =>
    (firstOverLimit nestingLimit (stream.tokens.toList.map (·.decoded)) 0).map
      fun span => .nesting span nestingLimit

/-- `nestingRefusal` refuses exactly the lexed sources whose nesting leaves the limit, and every
refusal is the resource refusal at one of the source's tokens. -/
theorem nestingRefusal_spec (input : Source) :
    (nestingRefusal input = none ↔
      ∀ stream, Lex.lexStream input = .ok stream →
        ∀ reached ∈ ((stream.tokens.toList.map (·.decoded)).map (·.value.kind)).scanl nestingStep 0,
          WithinLimit (reached, nestingLimit)) ∧
    ∀ refusal, nestingRefusal input = some refusal →
      ∃ stream span, Lex.lexStream input = .ok stream ∧
        (∃ token ∈ stream.tokens.toList, token.decoded.span = span) ∧
        refusal = .nesting span nestingLimit ∧ refusal.exitCode = 2 ∧ refusal.code = "RESOURCE" := by
  unfold nestingRefusal
  cases lexed : Lex.lexStream input with
  | error _ =>
    refine ⟨⟨fun _ _ same => ?_, fun _ => rfl⟩, fun _ h => ?_⟩
    · cases same
    · cases h
  | ok stream =>
    refine ⟨?_, ?_⟩
    · rw [Option.map_eq_none_iff, firstOverLimit_eq_none_iff _ _ _ (Nat.zero_le _)]
      exact ⟨fun h _ same => by cases same; exact h, fun h => h stream rfl⟩
    · intro refusal h
      obtain ⟨span, found, rfl⟩ := Option.map_eq_some_iff.mp h
      obtain ⟨token, member, same⟩ := firstOverLimit_mem _ _ _ _ found
      obtain ⟨retained, inStream, rfl⟩ := List.mem_map.mp member
      exact ⟨stream, span, rfl, ⟨retained, inStream, same⟩, rfl, rfl, rfl⟩

end Concrete.Driver
