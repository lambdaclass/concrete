import ConcreteSpec.Spec.Manifest
import ConcreteSpec.Spec.ProjectPolicy
import ConcreteSpec.Spec.BackendPolicy
import ConcreteSpec.Spec.Accounting
import ConcreteSpec.Spec.Const
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Own
import ConcreteSpec.Spec.Slice0Rules
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Surface1

/-!
# Diagnostic rule registry

A diagnostic cites the Lean declaration that states its rule and that rule's own revision
(`RuleId`, defined in `Ident`). This is the complete registry declaration.
Later pieces register rules when their definitions and evidence land, importing their owning
modules here. An entry records identity, not approval or a second definition of the rule.

`scripts/spec/rules.sh` reads entries and documentation from the built Lean environment. It
requires a declared decision-row citation and separate elaborated accepted and refused proofs
for each entry. Source-path and source-path span rules cite R-0709 and an existing decision
anchor. Example links use Lean declaration names, the identities used by the site.
-/

namespace ConcreteSpec.Core

/-- Acceptance evidence applies the owning rule's judgment to a concrete input.
The exporter recognizes this proposition's elaborated type, without unfolding the wrapper. -/
def RuleAccepted {Input : Sort _} (rule : Input → Prop) (input : Input) : Prop :=
  rule input

/-- Refusal evidence proves the negation of the same judgment on a concrete input. -/
def RuleRefused {Input : Sort _} (rule : Input → Prop) (input : Input) : Prop :=
  ¬ rule input

/-- A named conformance theorem linked to its owning rule. Its proposition supplies the verdict.
An inspectable example reduces, with default transparency, to closed constructor/literal data.
Traverse every argument of every constructor application, including parameters and dictionaries,
without slicing: skip proofs (terms whose type is a proposition); recursively check every other
argument. Data terms must reduce to constructor/literal trees. Type terms in parameters or indices
must reduce to closed sort/inductive type expressions, with every argument checked by this same
rule. Runtime fields whose type is a sort, including Prop and Type fields, are refused outright.
Free variables, metavariables, stuck terms, unreduced families and exhausted bounds are refused.
Top-level proof, proposition and type inputs are refused. The kernel and trust gates own proofs;
proof bodies do not identify the example. -/
structure RuleExample where
  rule : Lean.Name
  declaration : Lean.Name

/-- Slice 0 rule identities, including their revisions. -/
def slice0Rules : List RuleId :=
  [⟨``Slice0Rules.Lexed, 2⟩,
   ⟨``Slice0Rules.ParserCanStep, 1⟩,
   ⟨``Slice0Rules.Predictive, 1⟩,
   ⟨``Slice0Rules.Parsed, 1⟩,
   ⟨``Slice0Rules.EntryName, 1⟩,
   ⟨``Slice0Rules.Returns, 1⟩,
   ⟨``Slice0Rules.ReachableBody, 1⟩,
   ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩,
   ⟨``Slice0Rules.LocalBound, 1⟩,
   ⟨``Slice0Rules.FreshLocal, 1⟩,
   ⟨``Slice0Rules.UnreservedLocal, 2⟩,
   ⟨``Slice0Rules.NamedBinding, 1⟩,
   ⟨``Slice0Rules.DecimalLiteral, 1⟩,
   ⟨``Slice0Rules.AdmittedProduction, 3⟩,
   ⟨``Slice0Rules.LiteralTyped, 1⟩,
   ⟨``Slice0Rules.Admitted, 1⟩,
   ⟨``Slice0Rules.LocalsUsed, 1⟩,
   ⟨``Slice0Rules.AdditionFits, 1⟩,
   ⟨``Slice0Rules.WithinLimit, 1⟩]

/-- The rule identities slice 1 adds to slice 0's, a segment of `registeredRules`, so registering
a slice 1 rule is adding it here: the ownership, wildcard, abort-readiness and whole-program
admission rules its Core refusals cite (`StageInterface.CoreContext.rule` for the returning and
aborting contexts), the struct declaration rule of its preparation, the mandatory language-rules
pin with its value rule (R-0603), the predictable policy's clause judgment (R-0576) and the value
rules of its `[policy]` table (`Manifest.PolicyClauseValueAccepted`, `MaxStackBytesAccepted`;
R-0589). `MaxStackBytesAccepted@1` is registered once, here, although the compiler's stage
(`Manifest.schemaV0_1`, slice 0's closure) already cites it for `policy.max-stack-bytes`. The
table's items are judged by `Manifest.SchemaItemKnown`, registered with the manifest rules. -/
def slice1Rules : List RuleId :=
  [⟨``OwnershipRule.FreshBinder, 1⟩, ⟨``OwnershipRule.FreshPattern, 1⟩,
   ⟨``OwnershipRule.ReadAllowed, 1⟩, ⟨``OwnershipRule.ReturnDischarged, 1⟩,
   ⟨``WildcardPermitted, 1⟩, ⟨``AbortReady, 1⟩, ⟨``ProgramPermitted, 1⟩,
   Surface1.structDeclaredRule, Project.languagePinRule,
   Project.Manifest.languageRulesVersionValueRule, Project.clauseRule,
   Project.Manifest.policyClauseValueRule, Project.Manifest.maxStackBytesRule]

/-- Diagnostic rule identities, in specification order. Each judgment delegates to its owning
definition; registration adds no language policy. -/
def registeredRules : List RuleId :=
  [⟨``ConstsPermitted, 1⟩, ⟨``Own.OwnerPermitted, 1⟩, ⟨``Own.LoanPermitted, 1⟩,
   ⟨``Own.EndPermitted, 1⟩, ⟨``Own.MovePermitted, 1⟩,
   ⟨``Own.DropPermitted, 1⟩, ⟨``Own.LeavePermitted, 1⟩,
   ⟨``Leak.Account.WF, 1⟩, ⟨``Leak.ResetConserved, 1⟩, ⟨``Leak.SignedNetSound, 1⟩,
   ⟨``Leak.ByteBoundSound, 1⟩, ⟨``Leak.ByteBoundSoundOptional, 1⟩, ⟨``Leak.ReportSound, 1⟩,
   ⟨``Leak.FiniteActionPermitted, 1⟩, ⟨``Leak.FiniteSequencePermitted, 1⟩] ++ SourcePath.Reason.inOrder.map SourcePath.Reason.ruleId ++
  [SourcePath.Project.Reason.caseCollision, .fileDirectoryConflict, .duplicate].map
    SourcePath.Project.Reason.ruleId ++
  [⟨``SourcePathSpan.FilePresent, 2⟩, ⟨``SourcePathSpan.SlotResolves, 1⟩,
   ⟨``SourcePathSpan.OrderedOffsets, 2⟩,
   ⟨``SourcePathSpan.EndInSource, 2⟩, ⟨``SourcePathSpan.LineMatches, 2⟩,
   ⟨``SourcePathSpan.ColumnMatches, 2⟩,
   Project.Manifest.sizeRule, Project.Manifest.encodingRule,
   Project.Manifest.depthRule, Project.Manifest.syntaxRule, Project.Manifest.schemaItemRule,
   Project.Manifest.ssaWorkTicksRule] ++ slice0Rules ++ slice1Rules ++ BackendPolicy.rules

/-- Historical diagnostic IDs retained when a dependency changed the judgment.
DepthAccepted@2 checks path depth in source order, including before later malformed text.
DepthAccepted@3 also reaches array-of-tables headers and containers after floats and date-times,
which revision 2's recognizer refused as malformed first.
SchemaItemKnown@2 knows the root key `language-rules-version` and no longer sets `[policy]` and
`[assumptions]` apart as pending (docs/decisions.md#decided-2026-12-06-language-rules-pin).
SchemaItemKnown@3 also judges arrays of tables (`Manifest.Item.arrayTable`), none known in 0.1.
SchemaItemKnown@4, the stack-budget amendment's revision, knows the `[policy]` table and the policy
keys a stage admits: at the compiler's stage (`Manifest.schemaV0_1`) `policy.max-stack-bytes`
alone (docs/decisions.md#amendment-2026-12-06-stack-budget), at slice 1's every key, and at the
stage that admits none exactly revision 3's items
(docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite).
SyntaxAccepted@2 accepts every TOML 1.0.0 integer form (`Manifest.integer?`: underscores between
digits, `0x`, `0o` and `0b`), where revision 1 accepted only signed decimal digits.
SyntaxAccepted@3 accepts the whole TOML 1.0.0 grammar within the bounds: floats
(`Manifest.float?`), date-times (`Manifest.dateTime?`) and arrays of tables (ISS-0162).
AdmittedProduction@3 delegates to `GrammarData.AdmittedAt 0`, admitting the shared
grammar's slice-0 productions including empty declarations (`.endDecls`).
TableVersionsAccepted@1 gave `[policy]` and `[assumptions]` their own schema revisions. The
language-rules pin selects the whole manifest schema, with no per-table versions
(docs/decisions.md#converged-2026-12-06-pin-design, item 2), so it has no successor. -/
def retiredRuleIds : List RuleId :=
  [⟨`ConcreteSpec.Project.Manifest.DepthAccepted, 1⟩, ⟨`ConcreteSpec.Core.Slice0Rules.AdmittedProduction, 2⟩,
   ⟨`ConcreteSpec.Project.Manifest.SchemaItemKnown, 1⟩, ⟨`ConcreteSpec.Project.Manifest.SyntaxAccepted, 1⟩,
   ⟨`ConcreteSpec.Project.Manifest.DepthAccepted, 2⟩, ⟨`ConcreteSpec.Project.Manifest.SchemaItemKnown, 2⟩,
   ⟨`ConcreteSpec.Project.Manifest.SyntaxAccepted, 2⟩,
   ⟨`ConcreteSpec.Project.TableVersionsAccepted, 1⟩, ⟨`ConcreteSpec.Project.Manifest.SchemaItemKnown, 3⟩]

/-- A rule reference whose exact name and revision occur in the registry. -/
abbrev RegisteredRule := { rule : RuleId // rule ∈ registeredRules }

/-- Check an incoming reference, including its revision. -/
def validateRule (rule : RuleId) : Option RegisteredRule :=
  if h : rule ∈ registeredRules then some ⟨rule, h⟩ else none

/-- Generate a reference for the current revision of a declaration. -/
def referenceRule (name : Lean.Name) : Option RegisteredRule :=
  (registeredRules.find? (fun rule => rule.name == name)).bind validateRule

/-- Rule references required for the slice's conformance coverage. Coverage is cumulative: slice 1
requires slice 0's rules, in their order, and then its own additions. An unregistered slice has
no coverage claim. -/
def rulesForSlice (slice : SliceId) : Option (List RegisteredRule) :=
  if slice.n.val = 0 then
    some (slice0Rules.attach.map fun entry =>
      ⟨entry.val, List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ entry.property))⟩)
  else if slice.n.val = 1 then
    have registered : ∀ rule ∈ slice0Rules ++ slice1Rules, rule ∈ registeredRules := fun rule h => by
      unfold registeredRules
      rcases List.mem_append.mp h with h | h
      · exact List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ h))
      · exact List.mem_append_left _ (List.mem_append_right _ h)
    some ((slice0Rules ++ slice1Rules).attach.map fun entry =>
      ⟨entry.val, registered _ entry.property⟩)
  else none

/-- Missing conformance coverage, in the order of `rulesForSlice`. Coverage is revision-specific. -/
def missingRules (slice : SliceId) (exercised : List RegisteredRule) :
    Option (List RegisteredRule) :=
  (rulesForSlice slice).map fun rules =>
    rules.filter fun rule => !(exercised.any fun hit => hit.val == rule.val)

end ConcreteSpec.Core

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.RuleAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.RuleRefused.eq_1
