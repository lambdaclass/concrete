import Concrete.LexWorkBound
import Concrete.Lex
import Concrete.Refusal

/-!
# The source resource limits of `concrete build`

`concrete build` measures the lexed token stream before the registered chain runs
(`Driver.selectBuild`). It refuses a source that leaves either limit below as a resource refusal
under `Slice0Rules.WithinLimit@1` (`RESOURCE`, exit 2), the rule and class of the lexer's digit
limit:

* **Token count** (`tokenLimit`, 8,192). The registered parser (`ConcreteSpec.StageGrammarCore.parseSymbol`
  and `parseArgs`, sealed) is not tail recursive. It descends once per symbol of a right-recursive
  production (`sumTail`, `productTail`, `body`, `structs`, `elseBody`, …), so its native stack
  grows with the number of tokens even when no delimiter nests (audit 2026-12-11 B6, round 2). The
  later passes recurse over statement lists and expression trees whose length and depth the token
  count also bounds.
* **Delimiter nesting** (`nestingLimit`, 256). Each open `(` or `{` adds parser frames of its own.

## The stack the limits are sized for

Lean 4.35 runs `main` on a thread of its own (`lean_run_main`, `src/runtime/thread.cpp`). Its stack
is `LEAN_STACK_SIZE_KB` KiB plus a 128 KiB reserve, and 1 GiB when the variable is unset;
`ulimit -s` does not apply to it. Only `LEAN_MAIN_USE_THREAD=0` runs `main` on the process stack,
which `ulimit -s` sets. The limits are sized for an 8 MiB stack: run with `LEAN_STACK_SIZE_KB=8192`,
`concrete build` builds or refuses every source the measurements below cover without aborting, and
the controls in `tests.sh` (`tests:token-limit`, `tests:token-length`, `tests:stack-control`) run it
that way. A stack smaller than 8 MiB is outside what is measured.

## What recurses on the native stack

Every function reachable from `main` in the generated C whose call graph has a cycle (a call that
Lean did not compile into a loop) was classified in round 3 of the audit
([the list](../../docs/slice0/NATIVE_STACK.md)). The scanners whose depth grew with the bytes of one
token or argument now run in constant stack, through loops proved equal to their definitions
(`@[csimp]`): `Lex.scanIdentBody` (identifiers, labels, integer suffixes) and `Lex.stringBody`, as the
loops of the charged scanner (`Concrete/LexWork.lean`),
`NameTrie.lookupWithWork` and `insertWithWork` (eight frames per byte of a name) and
`SourcePath.scan` (one frame per `/` of the argument path). The rest recurse to a depth that fixed
data, a value's width, the manifest's own limits, or the token count and the nesting bound. For the
last class the bound on the depth is measured, not proved: the sealed parser and the passes after it
recurse over lists and trees that the token count bounds, at a stack cost per token that depends on
the source's shape.

## Measurements

Each row gives the smallest `LEAN_STACK_SIZE_KB` at which the source does not abort and the largest
below it at which it does, found by bisection on 6c447c86 (the scanners above already in constant
stack), 2026-12-12. Programs in slice 0 ran on both backends, which agreed in every row, with the SSA
work limit at its maximum (`budgets.ssa-work-ticks = 9000000000000000000`) so that every pass runs;
the parser's shapes ran on LLVM. The source-path loop and the lower token limit came after 6c447c86;
neither changes how a source within the limits runs. `tests.sh` reruns the worst rows under 8 MiB.

Programs in slice 0, through the backends:

| Source | Tokens | Outcome | Passes at | Aborts at |
| --- | ---: | --- | ---: | ---: |
| `return 1 + 0 + … + 0;`, 4,090 additions | 8,191 | LLVM builds; LCB refuses (value limit, exit 2) | 4,096 KiB | 3,968 KiB |
| the same inside 255 parentheses, 3,835 additions | 8,191 | as above | 3,776 KiB | 3,712 KiB |
| `return (0) + (0) + …;`, 2,045 groups | 8,189 | as above | 1,984 KiB | 1,920 KiB |
| 2,728 statements `return 1;` (LLVM) | 8,192 | Core refusal (unreachable code, exit 1) | 2,624 KiB | 2,560 KiB |
| 1,167 chained bindings `let aᵢ: u8 = aᵢ₋₁;` | 8,187 | builds on both backends | 1,536 KiB | 1,504 KiB |
| 908 chained bindings `let aᵢ: u8 = aᵢ₋₁ + 0;` | 8,190 | LLVM builds; LCB refuses (value limit) | 1,152 KiB | 1,120 KiB |

Sources outside slice 0, refused after parsing (`AdmittedProduction@3`, exit 1), the parser's
shapes:

| Source | Tokens | Passes at | Aborts at |
| --- | ---: | ---: | ---: |
| `if true { } else if true { } …`, 1,635 arms | 8,190 | 3,776 KiB | 3,712 KiB |
| the same inside 254 nested `if true {`, 1,432 arms | 8,191 | 3,584 KiB | 3,520 KiB |
| `if true + 0 + … { }` and `return 1 * 1 * …;` | 8,191–8,192 | 3,136 KiB | 3,072 KiB |
| 2,045 `struct Sᵢ {}`, and 2,045 calls `f();` | 8,191 | 2,368 KiB | 2,304 KiB |
| 1,021 arms `else if true { return 1; }` | 8,189 | 2,304 KiB | 2,240 KiB |
| `return x + move x + …;`, 2,724 additions | 8,190 | 2,048 KiB | 1,984 KiB |
| 1,168 `let _: u8 = 1;`; 1,022 `let mut m: u8 = 1;`; 908 `let _: S = S {};` | 8,187 | 1,536 KiB or less | 1,504 KiB or less |
| `return 1 * 1 + 0 * …;`; 2,045 `if true { }`; 1,168 `if false { return 1; }` | 8,187–8,191 | 1,504 KiB or less | 1,472 KiB or less |

The scans of a single token's or argument's bytes were measured under 1 MiB: a valid program with a
million-byte name builds on both backends, and a four-million-byte name, string, unterminated string,
label or integer suffix, and a 120,000-byte source path, are refused without aborting.

The worst measured source needs half of the 8 MiB. Before the limit was lowered from 65,536 to
8,192 tokens, every such source at 65,536 tokens aborted under 8 MiB (audit round 2, agy 2), and
round 2's measurements had run on the 1 GiB default stack in the belief that `ulimit -s` applied.

A source the lexer refuses is not measured. Its lexical refusal is the registered chain's, and the
parser never runs on it. The limits preempt the parser's and the later stages' refusals, as the
digit limit does. Within the measurement the earliest token that leaves a limit is reported
([refusal precedence](../../docs/decisions.md#decided-2026-11-28-refusal-precedence): the earliest
primary occurrence within a stage); a token that leaves both reports its nesting.

The registered chain itself (`Driver.build`) is unchanged; the limits are a precondition
`concrete build` checks before running it, and the source is lexed twice (once here, once by the
registered chain). Moving the limits into the
registered front, so that every consumer of the chain inherits them, needs a sealed change to the
lexer-to-parser stage contract (next reseal), as does a parser whose stack does not grow with the
token count.

The depth after a token counts the `(` and `{` before it, through it, that are not yet closed. A
closing delimiter at depth 0 leaves 0 (the parser refuses it). `firstOverLimit_eq_none_iff` states
the scan's meaning: it finds nothing exactly when every depth reached satisfies `WithinLimit`
against the nesting limit and the token count satisfies it against the token limit.
-/

namespace Concrete.Driver

open ConcreteSpec.StageInterface (Located TokenValue Terminal FileSpan Source)
open ConcreteSpec.Core.Slice0Rules (WithinLimit)

/-- The inclusive token limit: a source may have at most 8,192 tokens. It is sized for an 8 MiB
stack (module header, "Measurements"). -/
def tokenLimit : Nat := 8192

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
