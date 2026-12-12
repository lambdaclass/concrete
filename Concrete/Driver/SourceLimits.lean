import Concrete.Lex
import Concrete.Refusal

/-!
# The source resource limits of `concrete build`

`concrete build` measures the lexed token stream before the registered chain runs
(`Driver.selectBuild`). It refuses a source that leaves either limit below as a resource refusal
under `Slice0Rules.WithinLimit@1` (`RESOURCE`, exit 2), the rule and class of the lexer's digit
limit:

* **Token count** (`tokenLimit`). The registered parser (`ConcreteSpec.StageGrammarCore.parseSymbol`
  and `parseArgs`, sealed) is not tail recursive. It descends once per symbol of a right-recursive
  production (`sumTail`, `productTail`, `body`, `structs`, `elseBody`, …), so its native stack
  grows with the number of tokens even when no delimiter nests (audit 2026-12-11 B6, round 2). The
  later passes recurse over statement lists and expression trees whose length and depth the token
  count also bounds.
* **Delimiter nesting** (`nestingLimit`). Each open `(` or `{` adds parser frames of its own.

The limits are chosen from measurements, not from a proof of stack use. Before them, these
sources at delimiter depth at most 1 aborted with a stack overflow (exit 134) under the 8 MiB
stack the CLI runs with (`ulimit -s 8192`, `--backend llvm`, at a13c4ffb):

| Source shape | Tokens per repeat | Aborted from about |
| --- | ---: | ---: |
| `if 1 {} else if 1 {} …` | 5 | 2.2 million tokens |
| `return 1 * 1 * …;` | 2 | 2.6 million tokens |
| `return 1; return 1; …` | 3 | 3.2 million tokens |
| `struct A {} struct A {} …` | 4 | 3.5 million tokens |

and `(` nesting aborted between 600,000 and 900,000 levels. The measurements at `tokenLimit` are
recorded at its definition. Each of the sources above is now refused at its 65,537th token without
aborting (`tests.sh`, `tests:token-limit`): the lexer reads all of it first (up to 15 MB in the
controls) and did not abort.

A source the lexer refuses is not measured. Its lexical refusal is the registered chain's, and the
parser never runs on it. The limits preempt the parser's and the later stages' refusals, as the
digit limit does. Within the measurement the earliest token that leaves a limit is reported
([refusal precedence](../../docs/decisions.md#decided-2026-11-28-refusal-precedence): the earliest
primary occurrence within a stage); a token that leaves both reports its nesting.

The registered chain itself (`Driver.build`) is unchanged; the limits are a precondition
`concrete build` checks before running it, and the source is lexed twice (once here, once by the
registered chain). Moving the limits into the
registered front, so that every consumer of the chain inherits them, needs a sealed change to the
lexer-to-parser stage contract (next reseal).

The depth after a token counts the `(` and `{` before it, through it, that are not yet closed. A
closing delimiter at depth 0 leaves 0 (the parser refuses it). `firstOverLimit_eq_none_iff` states
the scan's meaning: it finds nothing exactly when every depth reached satisfies `WithinLimit`
against the nesting limit and the token count satisfies it against the token limit.
-/

namespace Concrete.Driver

open ConcreteSpec.StageInterface (Located TokenValue Terminal FileSpan Source)
open ConcreteSpec.Core.Slice0Rules (WithinLimit)

/-- The inclusive token limit: a source may have at most 65,536 tokens.

Measured just below the limit under `ulimit -s 2048`, a quarter of the CLI's stack, with
`budgets.ssa-work-ticks` at 9,000,000,000,000,000,000 unless stated (2026-12-12):
* 9,359 chained bindings `let xᵢ: u8 = xᵢ₋₁;` (65,531 tokens) build on both backends;
* 7,279 chained additions `let xᵢ: u8 = xᵢ₋₁ + 0;` (65,529 tokens) build on LLVM; LCB refuses
  them by its value limit (`BACKEND-LIMIT`, exit 2);
* `return 1 + 0 + … + 0;` (65,533 tokens; a left-nested tree 32,762 deep) passes the parser, the
  elaborator, Core and lowering, and is refused by the SSA checker's default budget of
  64,000,000 ticks (exit 2) on both backends. With the maximum budget, under the CLI's 8 MiB
  stack, it builds on LLVM, after 3,922 s (the superlinear pre-SSA and SSA work of ISS-0154's
  class; a time cost, not an abort).
None aborted. This is evidence for these shapes, not a bound on every pass: a pass whose stack per
token exceeds these by more than the remaining factor could still abort below the limit. -/
def tokenLimit : Nat := 65536

/-- The inclusive nesting limit: open delimiters may nest at most 256 deep. -/
def nestingLimit : Nat := 256

/-- The limit of each measure. -/
def _root_.Concrete.SourceMeasure.limit : SourceMeasure → Nat
  | .tokens => tokenLimit
  | .nesting => nestingLimit

/-- The nesting depth after one token. -/
def nestingStep (depth : Nat) (kind : Terminal) : Nat :=
  match kind with
  | .lparen | .lbrace => depth + 1
  | .rparen | .rbrace => depth - 1
  | _ => depth

/-- The first token, scanning from `depth` open delimiters and `count` earlier tokens, after which
the nesting exceeds `depthLimit` or the token count exceeds `countLimit`, with the measure it
leaves (nesting when it leaves both). Tail recursive, so it runs in constant stack. -/
def firstOverLimit (depthLimit countLimit : Nat) :
    List (Located TokenValue) → Nat → Nat → Option (SourceMeasure × FileSpan)
  | [], _, _ => none
  | token :: rest, depth, count =>
    let next := nestingStep depth token.value.kind
    if depthLimit < next then some (.nesting, token.span)
    else if countLimit < count + 1 then some (.tokens, token.span)
    else firstOverLimit depthLimit countLimit rest next (count + 1)

/-- `WithinLimit` by its definition, proved by `Iff.rfl` so that this module realizes none of the
rule's equation lemmas (their owner is `ConcreteSpec.Spec.Slice0Rules`; `import_fidelity.sh`). -/
private theorem withinLimit_iff (measured limit : Nat) :
    WithinLimit (measured, limit) ↔ measured ≤ limit := Iff.rfl

private theorem start_mem_scanl (f : Nat → Terminal → Nat) (start : Nat) :
    ∀ kinds : List Terminal, start ∈ kinds.scanl f start
  | [] => by simp
  | _ :: _ => by simp [List.scanl_cons]

/-- The scan finds nothing exactly when every depth it reaches is within the nesting limit and the
count of the tokens it scans, after `count` earlier ones, is within the token limit. -/
theorem firstOverLimit_eq_none_iff (depthLimit countLimit : Nat) :
    ∀ (tokens : List (Located TokenValue)) (depth count : Nat),
      depth ≤ depthLimit → count ≤ countLimit →
      (firstOverLimit depthLimit countLimit tokens depth count = none ↔
        (∀ reached ∈ (tokens.map (·.value.kind)).scanl nestingStep depth,
          WithinLimit (reached, depthLimit)) ∧
        WithinLimit (count + tokens.length, countLimit))
  | [], depth, count, within, counted => by
    simp [firstOverLimit, withinLimit_iff, within, counted]
  | token :: rest, depth, count, within, counted => by
    have tail := firstOverLimit_eq_none_iff depthLimit countLimit rest
      (nestingStep depth token.value.kind) (count + 1)
    simp only [withinLimit_iff] at tail ⊢
    simp only [firstOverLimit, List.map_cons, List.scanl_cons, List.mem_cons, forall_eq_or_imp,
      List.length_cons]
    by_cases over : depthLimit < nestingStep depth token.value.kind
    · simp only [over, ite_true, reduceCtorEq, false_iff]
      rintro ⟨⟨_, all⟩, _⟩
      have := all _ (start_mem_scanl _ _ _)
      omega
    · simp only [over, ite_false]
      by_cases full : countLimit < count + 1
      · simp only [full, ite_true, reduceCtorEq, false_iff]
        rintro ⟨_, _⟩
        omega
      · simp only [full, ite_false]
        rw [tail (by omega) (by omega)]
        constructor
        · rintro ⟨all, fits⟩
          exact ⟨⟨within, all⟩, by omega⟩
        · rintro ⟨⟨_, all⟩, fits⟩
          exact ⟨all, by omega⟩

/-- A span the scan reports is the span of one of the scanned tokens. -/
theorem firstOverLimit_mem (depthLimit countLimit : Nat) :
    ∀ (tokens : List (Located TokenValue)) (depth count : Nat) (measure : SourceMeasure)
      (span : FileSpan),
      firstOverLimit depthLimit countLimit tokens depth count = some (measure, span) →
        ∃ token ∈ tokens, token.span = span
  | [], _, _, _, _, h => by simp [firstOverLimit] at h
  | token :: rest, depth, count, measure, span, h => by
    simp only [firstOverLimit] at h
    by_cases over : depthLimit < nestingStep depth token.value.kind
    · simp only [over, ite_true, Option.some.injEq, Prod.mk.injEq] at h
      exact ⟨token, List.mem_cons_self, h.2⟩
    · simp only [over, ite_false] at h
      by_cases full : countLimit < count + 1
      · simp only [full, ite_true, Option.some.injEq, Prod.mk.injEq] at h
        exact ⟨token, List.mem_cons_self, h.2⟩
      · simp only [full, ite_false] at h
        obtain ⟨found, member, same⟩ :=
          firstOverLimit_mem depthLimit countLimit rest _ _ measure span h
        exact ⟨found, List.mem_cons_of_mem _ member, same⟩

/-- The source-limit refusal of a source: `none` if the lexer refuses it (the registered chain
reports that refusal) or if its token count and nesting stay within `tokenLimit` and
`nestingLimit`. -/
def sourceLimitRefusal (input : Source) : Option Refusal :=
  match Lex.lexStream input with
  | .error _ => none
  | .ok stream =>
    (firstOverLimit nestingLimit tokenLimit (stream.tokens.toList.map (·.decoded)) 0 0).map
      fun (measure, span) => .sourceLimit measure span measure.limit

/-- `sourceLimitRefusal` refuses exactly the lexed sources whose nesting or token count leaves its
limit, and every refusal is the resource refusal at one of the source's tokens. -/
theorem sourceLimitRefusal_spec (input : Source) :
    (sourceLimitRefusal input = none ↔
      ∀ stream, Lex.lexStream input = .ok stream →
        (∀ reached ∈ ((stream.tokens.toList.map (·.decoded)).map (·.value.kind)).scanl
            nestingStep 0, WithinLimit (reached, nestingLimit)) ∧
        WithinLimit (stream.tokens.size, tokenLimit)) ∧
    ∀ refusal, sourceLimitRefusal input = some refusal →
      ∃ stream measure span, Lex.lexStream input = .ok stream ∧
        (∃ token ∈ stream.tokens.toList, token.decoded.span = span) ∧
        refusal = .sourceLimit measure span measure.limit ∧ refusal.exitCode = 2 ∧
        refusal.code = "RESOURCE" := by
  unfold sourceLimitRefusal
  cases lexed : Lex.lexStream input with
  | error _ =>
    refine ⟨⟨fun _ _ same => ?_, fun _ => rfl⟩, fun _ h => ?_⟩
    · cases same
    · cases h
  | ok stream =>
    refine ⟨?_, ?_⟩
    · rw [Option.map_eq_none_iff,
        firstOverLimit_eq_none_iff _ _ _ _ _ (Nat.zero_le _) (Nat.zero_le _)]
      simp only [Nat.zero_add, List.length_map, Array.length_toList]
      exact ⟨fun h _ same => by cases same; exact h, fun h => h stream rfl⟩
    · intro refusal h
      obtain ⟨⟨measure, span⟩, found, rfl⟩ := Option.map_eq_some_iff.mp h
      obtain ⟨token, member, same⟩ := firstOverLimit_mem _ _ _ _ _ _ _ found
      obtain ⟨retained, inStream, rfl⟩ := List.mem_map.mp member
      exact ⟨stream, measure, span, rfl, ⟨retained, inStream, same⟩, rfl, rfl, rfl⟩

end Concrete.Driver
