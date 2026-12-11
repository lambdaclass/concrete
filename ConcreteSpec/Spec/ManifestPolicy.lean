import ConcreteSpec.Spec.Manifest

/-!
# Slice 1's `[policy]` table in the language-rules 0.1 manifest schema

PROPOSED: part of the specification before Core freeze. The 0.1 schema is unfrozen until A2c and
immutable after it; each change before then bumps the revisions of the rules it changes and the
specification version (docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite, Q3).

Slice 1 grows the 0.1 schema (`schemaV0_1`) with the root table `policy`
(docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite, Q1). Its keys are the explicit
clauses of the predictable policy (R-0576, docs/decisions.md#decided-project-predictable-policy)
and the stack budget of the stack-budget amendment
(docs/decisions.md#amendment-2026-12-06-stack-budget):

| key | value | meaning |
|---|---|---|
| `no-alloc` | boolean | `true` requires `Clause.noAlloc` of every function |
| `no-blocking` | boolean | `true` requires `Clause.noBlocking` |
| `no-foreign-calls` | boolean | `true` requires `Clause.noForeignCalls` |
| `terminates` | boolean | `true` requires `Clause.terminates` |
| `stack-bound` | boolean | `true` requires `Clause.stackBound` |
| `max-stack-bytes` | integer from 1 through 9223372036854775807 | the whole program's stack budget in bytes |

* **Spelling.** Keys are kebab-case with exactly one spelling each (`PolicyKey.spelling`); there
  are no aliases, so `no_alloc`, `noAlloc`, `no-ffi` and `max_stack_bytes` are unknown keys, and
  there is no `predictable` mode word: the clauses are written out
  (docs/decisions.md#decided-2026-11-22-explicit-policy-clauses).
* **Values.** A clause key holds a TOML boolean; `false` requires nothing, like an absent key.
  `max-stack-bytes` holds a TOML integer, in any TOML 1.0.0 form (`integer?`), from 1 through
  `maxStackBytesMax`. A value of another type or out of range is refused at the value's span.
* **Assumptions.** Each required clause accepts no named assumption
  (`Policy.requirements`, `Requirement.acceptableAssumptions = []`): this is the slice 1 policy's
  explicit statement under Q13 that no trusted assumption is acceptable. `[assumptions]` stays a
  reserved table, refused by `SchemaItemKnown` (Q2).
* **Unknown items.** Every other item rooted at `policy` (another key, a subtable, an array of
  tables, `policy` assigned a value other than an inline table) is refused by `PolicyItemKnown`.
  Items not rooted at `policy` are judged exactly as in `schemaV0_1`.

**Staging.** The compiler still decodes with `schemaV0_1` through `schemaOf?`, which refuses
`[policy]` as unknown. Selecting `schemaV0_1Policy` there waits for the policy's enforcement:
admitting a clause the compiler does not check would turn a refusal into an unchecked
acceptance. That step's obligations are stated in docs/proposals/slice1-spec-plan.md (W1–W3).
-/

namespace ConcreteSpec.Project.Manifest
open ConcreteSpec.Core (RuleId)

/-- The full path of the policy table. -/
def policyPath : List String := ["policy"]

/-- The keys of slice 1's policy table. -/
inductive PolicyKey where
  | noAlloc | noBlocking | noForeignCalls | terminates | stackBound | maxStackBytes
  deriving DecidableEq, Repr

namespace PolicyKey

/-- Every key, in the order the decoded policy lists its clauses. -/
def all : List PolicyKey := [noAlloc, noBlocking, noForeignCalls, terminates, stackBound, maxStackBytes]

/-- The one written spelling of a key. -/
def spelling : PolicyKey → String
  | noAlloc => "no-alloc"
  | noBlocking => "no-blocking"
  | noForeignCalls => "no-foreign-calls"
  | terminates => "terminates"
  | stackBound => "stack-bound"
  | maxStackBytes => "max-stack-bytes"

/-- The key a written segment spells, if any. -/
def ofSpelling? (text : String) : Option PolicyKey := all.find? (·.spelling == text)

/-- A key's full path. -/
def path (key : PolicyKey) : List String := policyPath ++ [key.spelling]

/-- The predictable-policy clause a boolean key requires when `true`; none for the stack budget,
which bounds the final artifact (docs/decisions.md#amendment-2026-12-06-stack-budget, item 3). -/
def clause? : PolicyKey → Option Clause
  | noAlloc => some .noAlloc
  | noBlocking => some .noBlocking
  | noForeignCalls => some .noForeignCalls
  | terminates => some .terminates
  | stackBound => some .stackBound
  | maxStackBytes => none

theorem ofSpelling?_spelling (key : PolicyKey) : ofSpelling? key.spelling = some key := by
  cases key <;> decide

/-- Exactly one spelling per key: decoding a spelling gives back the key it spells. -/
theorem spelling_ofSpelling? {text : String} {key : PolicyKey} (h : ofSpelling? text = some key) :
    key.spelling = text := by
  unfold ofSpelling? at h
  have := List.find?_some h
  simpa using this

end PolicyKey

/-- Distinct keys have distinct spellings, and every key is listed. -/
example : (PolicyKey.all.map PolicyKey.spelling).Nodup ∧
    ∀ key : PolicyKey, key ∈ PolicyKey.all := ⟨by decide, by intro key; cases key <;> decide⟩

/-- No alias: other casings, separators, the snake_case examples of the explicit-clauses decision
and the mode word `predictable` spell no key. -/
example : ["no_alloc", "noAlloc", "No-Alloc", "no-ffi", "no_foreign_calls", "max_stack_bytes",
    "maxStackBytes", "stack_bound", "terminate", "predictable", "no-alloc ", ""].all
    (PolicyKey.ofSpelling? · = none) := by decide

/-- The key a full path names, if it is a key of the policy table. -/
def policyKey? : List String → Option PolicyKey
  | ["policy", segment] => PolicyKey.ofSpelling? segment
  | _ => none

theorem policyKey?_path (key : PolicyKey) : policyKey? key.path = some key :=
  PolicyKey.ofSpelling?_spelling key

/-- Whether a path is rooted at the policy table. -/
def policyRooted (path : List String) : Bool := path.head? == some "policy"

/-- The 0.1 schema's items rooted at `policy`: the table itself and its six keys, written as a
header, through dotted keys or as an inline table. No array of tables is known, and neither is a
subtable or another key. R-0576, R-0589 and
docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite own the policy table. -/
def PolicyItemKnown : Item → Prop
  | .table path => path = policyPath
  | .arrayTable _ => False
  | .key path => (policyKey? path).isSome = true

instance (item : Item) : Decidable (PolicyItemKnown item) :=
  match item with
  | .table path => inferInstanceAs (Decidable (path = policyPath))
  | .arrayTable _ => inferInstanceAs (Decidable False)
  | .key path => inferInstanceAs (Decidable ((policyKey? path).isSome = true))

/-- The decoded value of a clause key: a TOML boolean. Every other value type, a string `"true"`
and an integer `1` included, has none. -/
def clauseValue? : Value → Option Bool
  | .boolean b => some b
  | _ => none

/-- The value rule of the five clause keys: a TOML boolean (`clauseValue?`). A refused value is
refused at its span. R-0576 and docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite own
the policy table. -/
def PolicyClauseValueAccepted (value : Value) : Prop := (clauseValue? value).isSome = true

instance (value : Value) : Decidable (PolicyClauseValueAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

/-- The largest accepted stack budget (docs/decisions.md#amendment-2026-12-06-stack-budget,
item 2). -/
def maxStackBytesMax : Nat := 9223372036854775807

/-- The decoded stack budget: a TOML integer from 1 through `maxStackBytesMax`, in any of its TOML
forms (`integer?`). Zero, a negative or larger integer and every other value type have none. -/
def maxStackBytes? : Value → Option Nat
  | .integer n => if 1 ≤ n ∧ n ≤ maxStackBytesMax then some n.toNat else none
  | _ => none

/-- The value rule of `policy.max-stack-bytes`: an integer from 1 through `maxStackBytesMax`
(`maxStackBytes?`), refused at the value's span otherwise. The amendment names this rule
(docs/decisions.md#amendment-2026-12-06-stack-budget, item 1; R-0589). -/
def MaxStackBytesAccepted (value : Value) : Prop := (maxStackBytes? value).isSome = true

instance (value : Value) : Decidable (MaxStackBytesAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

def policyItemRule : RuleId := ⟨``PolicyItemKnown, 1⟩
def policyClauseValueRule : RuleId := ⟨``PolicyClauseValueAccepted, 1⟩
def maxStackBytesRule : RuleId := ⟨``MaxStackBytesAccepted, 1⟩

/-- The rule a schema refusal of `schemaV0_1` cites. -/
def SchemaError.rule : SchemaError → RuleId
  | .unknown .. => schemaItemRule
  | .languageRulesVersion .. => languageRulesVersionValueRule
  | .ssaWorkTicks .. => ssaWorkTicksRule

/-- The span a schema refusal of `schemaV0_1` cites: an unknown item's first path segment, or a
refused value. -/
def SchemaError.span : SchemaError → ByteSpan
  | .unknown _ span | .languageRulesVersion _ span | .ssaWorkTicks _ span => span

/-- The decoded policy: the clauses its keys require, in `PolicyKey.all` order, and its stack
budget, if written. -/
structure Policy where
  required : List Clause
  maxStackBytes : Option Nat
  deriving DecidableEq, Repr

/-- The requirements the policy places on every function in its scope, each accepting no named
assumption (Q13). -/
def Policy.requirements (policy : Policy) : List Requirement :=
  policy.required.map (⟨·, []⟩)

/-- What a manifest determines under slice 1's 0.1 schema. -/
structure PolicySettings where
  base : Settings
  policy : Policy
  deriving DecidableEq, Repr

/-- The first refusal of slice 1's 0.1 schema: one of `schemaV0_1`'s, or one about the policy
table. -/
inductive PolicySchemaError where
  | base (error : SchemaError)
  /-- An item rooted at `policy` that is not the table or one of its keys. -/
  | unknown (item : Item) (span : ByteSpan)
  /-- A clause key with a value that is not a boolean. -/
  | clauseValue (key : PolicyKey) (value : Value) (span : ByteSpan)
  /-- `policy.max-stack-bytes` with a value of the wrong type or outside its range. -/
  | maxStackBytes (value : Value) (span : ByteSpan)
  deriving DecidableEq, Repr

def PolicySchemaError.rule : PolicySchemaError → RuleId
  | .base error => error.rule
  | .unknown .. => policyItemRule
  | .clauseValue .. => policyClauseValueRule
  | .maxStackBytes .. => maxStackBytesRule

def PolicySchemaError.span : PolicySchemaError → ByteSpan
  | .base error => error.span
  | .unknown _ span | .clauseValue _ _ span | .maxStackBytes _ span => span

/-- Judge one item: by `PolicyItemKnown` if it is rooted at `policy`, else by `SchemaItemKnown`. -/
private def judgeItem (item : Item) (path : List String) (span : ByteSpan) :
    Except PolicySchemaError Unit :=
  if policyRooted path then
    unless decide (PolicyItemKnown item) do throw (.unknown item span)
  else
    unless decide (SchemaItemKnown item) do throw (.base (.unknown item span))

/-- Slice 1's 0.1 schema, after the pin gate. Like `schemaV0_1`: table headers in order, then
assignments in order, an inline table's assignment being the table at its path, and a known key's
value decoded before its form is considered. Items rooted at `policy` are judged by the policy
table's rules; every other item exactly as `schemaV0_1` judges it. -/
def schemaV0_1Policy (pin : Pin) (doc : Document) : Except PolicySchemaError PolicySettings := do
  for header in doc.tables do
    let item := if header.array then Item.arrayTable header.path else .table header.path
    judgeItem item header.path header.span
  let mut ticks := none
  let mut required : List PolicyKey := []
  let mut stack := none
  for entry in doc.entries do
    if entry.path = languageRulesVersionPath then continue
    else if entry.path = ssaWorkTicksPath then
      match ssaWorkTicks? entry.value with
      | some n => ticks := some n
      | none => throw (.base (.ssaWorkTicks entry.value entry.span))
    else
      match policyKey? entry.path with
      | some .maxStackBytes =>
        match maxStackBytes? entry.value with
        | some n => stack := some n
        | none => throw (.maxStackBytes entry.value entry.span)
      | some key =>
        match clauseValue? entry.value with
        | some true => required := key :: required
        | some false => pure ()
        | none => throw (.clauseValue key entry.value entry.span)
      | none =>
        let item := if entry.value = .inlineTable then Item.table entry.path else .key entry.path
        judgeItem item entry.path entry.key
  return ⟨⟨some pin, ticks⟩,
    ⟨PolicyKey.all.filterMap (fun key => if key ∈ required then key.clause? else none), stack⟩⟩

/-- A refusal of a whole manifest under slice 1's 0.1 schema, in the order the compiler's
`Driver.Project.decodeManifest` checks: the size, the bounded syntax, the pin gate, then the
schema. The text is already UTF-8. -/
inductive PolicyManifestRefusal where
  | size
  | syntax (error : Error)
  | pin (refusal : PinRefusal) (span : ByteSpan)
  | schema (error : PolicySchemaError)
  deriving DecidableEq, Repr

def PolicyManifestRefusal.rule : PolicyManifestRefusal → RuleId
  | .size => sizeRule
  | .syntax (.depth _) => depthRule
  | .syntax _ => syntaxRule
  | .pin .. => languagePinRule
  | .schema error => error.rule

def PolicyManifestRefusal.span : PolicyManifestRefusal → ByteSpan
  | .size => ⟨byteLimit, byteLimit + 1⟩
  | .syntax (.depth span) | .syntax (.malformed span) | .syntax (.redefined _ span) => span
  | .pin _ span => span
  | .schema error => error.span

/-- Decode a manifest's text under slice 1's 0.1 schema: the composition
`Driver.Project.decodeManifest` performs, with `schemaV0_1Policy` in place of `schemaOf?`. A
missing pin is cited at the document (`⟨0, 0⟩`), an unsupported one at its value. -/
def decodeV0_1Policy (text : String) : Except PolicyManifestRefusal PolicySettings := do
  unless decide (SizeAccepted text.utf8ByteSize) do throw .size
  let doc ← (parse depthLimit text).mapError .syntax
  let pin ← (pin? doc).mapError (.schema ∘ .base)
  let span := (pin.map Pin.span).getD ⟨0, 0⟩
  let _ ← (selectLanguage supportedLanguage (.project (pin.map Pin.version))).mapError (.pin · span)
  let some accepted := pin | throw (.pin .missing span)
  (schemaV0_1Policy accepted doc).mapError .schema

end ConcreteSpec.Project.Manifest
