import ConcreteSpec.Spec.Ident

/-!
# Project admission and policy over facts

PROPOSED: part of the specification before Core freeze. The typed boundary has no dependency
on the TOML field spelling or on the compiler backend. See R-0576, R-0589 and R-0603.
-/

namespace ConcreteSpec.Project
open ConcreteSpec.Core (RuleId FnId PremiseId SiteId)

-- A language rules identity is independent of the product, facts schema and spec header versions.
structure LanguageRulesVersion where
  major : Nat
  minor : Nat
  deriving DecidableEq, Repr

/-- The sole language rules implemented by this pre-freeze slice. -/
def supportedLanguage : LanguageRulesVersion := ⟨0, 1⟩

/-- The canonical text of a version, `MAJOR.MINOR` in decimal, as in `"0.1"`: the value of the
manifest's `language-rules-version` key and of the certificate's recorded version
(docs/decisions.md#decided-2026-12-06-language-rules-pin). -/
def LanguageRulesVersion.canonical (v : LanguageRulesVersion) : String :=
  s!"{v.major}.{v.minor}"

/-- A canonical decimal component: `0`, or an ASCII digit `1`–`9` followed by ASCII digits. -/
private def decimalComponent? : List Char → Option Nat
  | ['0'] => some 0
  | c :: cs =>
    if '1' ≤ c ∧ c ≤ '9' ∧ cs.all (fun d => '0' ≤ d ∧ d ≤ '9') then
      some ((c :: cs).foldl (fun n d => 10 * n + (d.toNat - '0'.toNat)) 0)
    else none
  | [] => none

/-- Decode the canonical text of a version: exactly two canonical decimal components separated
by one `.`. Leading zeros, signs, whitespace, other separators and non-ASCII digits have none. -/
def LanguageRulesVersion.ofCanonical? (text : String) : Option LanguageRulesVersion :=
  match text.toList.splitOn '.' with
  | [major, minor] => do return ⟨← decimalComponent? major, ← decimalComponent? minor⟩
  | _ => none

example : supportedLanguage.canonical = "0.1" := by decide
example : LanguageRulesVersion.ofCanonical? "0.1" = some supportedLanguage := by decide
example : LanguageRulesVersion.ofCanonical? "10.20" = some ⟨10, 20⟩ := by decide
example : ["", "0", "1", ".1", "0.", "0..1", "0.1.0", "00.1", "0.01", "+0.1", "-0.1", " 0.1",
    "0.1 ", "0,1", "0.1a", "a.1", "٠.١"].all (LanguageRulesVersion.ofCanonical? · = none) := by
  decide

inductive LanguageSelection where
  | standalone
  | project (pin : Option LanguageRulesVersion)
  deriving DecidableEq, Repr

/-- A single-file invocation selects the sole supported rules version. A manifest must supply
that same version explicitly. The slice's compiler supplies its supported identity.
Item 4, “Language-rules version”, in
docs/decisions.md#decided-2026-11-25-slice1-delegated records the selection behavior.
R-0603 and docs/decisions.md#decided-project-concrete-toml track the remaining schema work. -/
def LanguagePinAccepted (request : LanguageRulesVersion × LanguageSelection) : Prop :=
  match request.2 with
  | .standalone => True
  | .project pin => pin = some request.1

instance (request : LanguageRulesVersion × LanguageSelection) :
    Decidable (LanguagePinAccepted request) :=
  match request with
  | (_, .standalone) => inferInstanceAs (Decidable True)
  | (supported, .project pin) => inferInstanceAs (Decidable (pin = some supported))

def languagePinRule : RuleId := ⟨``LanguagePinAccepted, 1⟩

inductive PinRefusal where
  | missing
  | unsupported (requested supported : LanguageRulesVersion)
  deriving DecidableEq, Repr

def PinRefusal.ruleId (_ : PinRefusal) : RuleId := languagePinRule

def selectLanguage (supported : LanguageRulesVersion) (selection : LanguageSelection) :
    Except PinRefusal LanguageRulesVersion :=
  if LanguagePinAccepted (supported, selection) then .ok supported
  else
    match selection with
    | .project (some requested) => .error (.unsupported requested supported)
    | _ => .error .missing

theorem selectLanguage_correct (supported : LanguageRulesVersion) (selection : LanguageSelection) :
    selectLanguage supported selection = .ok supported ↔ LanguagePinAccepted (supported, selection) := by
  unfold selectLanguage
  split
  · rename_i h
    simp [h]
  · rename_i h
    cases selection with
    | standalone => simp [h]
    | project pin => cases pin <;> simp [h]

/-- A successful selection is the supported version. -/
theorem selectLanguage_ok {supported : LanguageRulesVersion} {selection : LanguageSelection}
    {version : LanguageRulesVersion} (selected : selectLanguage supported selection = .ok version) :
    version = supported := by
  unfold selectLanguage at selected
  split at selected
  · cases selected; rfl
  · split at selected <;> cases selected

/-- An analysis can report function-wide evidence or identify a particular site. -/
inductive EvidenceOrigin where
  | function
  | site (id : SiteId)
  deriving DecidableEq, Repr

/-- Established evidence retains its dependencies. Missing evidence and known violations are
different cases and both carry the reported source. -/
inductive Evidence (α : Type) where
  | established (value : α) (premises : List PremiseId) (source : EvidenceOrigin)
  | unknown (source : EvidenceOrigin)
  deriving Repr

inductive Clause where
  | noAlloc | noBlocking | noForeignCalls | terminates | stackBound | maxStackBytes (bytes : Nat)
  deriving DecidableEq, Repr

structure FunctionFacts where
  name : FnId
  allocates : Evidence Bool
  blocks : Evidence Bool
  callsForeign : Evidence Bool
  terminates : Evidence Bool
  stackBytes : Evidence Nat
  deriving Repr

/-- Each scope carries its own explicit assumption allowance. Conjunction preserves the
allowance of every inherited clause, including clauses repeated in a module or dependency. -/
structure Requirement where
  clause : Clause
  acceptableAssumptions : List PremiseId
  deriving DecidableEq, Repr

inductive Violation where
  | unknown | contradicted | unacceptedAssumption (id : PremiseId)
  deriving DecidableEq, Repr

structure PolicyRefusal where
  function : FnId
  clause : Clause
  source : EvidenceOrigin
  violation : Violation
  deriving DecidableEq, Repr

private def checkEvidence {α : Type} (requirement : Requirement) (function : FnId)
    (test : α → Bool) : Evidence α → Except PolicyRefusal Unit
  | .unknown source => .error ⟨function, requirement.clause, source, .unknown⟩
  | .established value premises source =>
    if !test value then .error ⟨function, requirement.clause, source, .contradicted⟩
    else
      match premises.find? (fun id => !requirement.acceptableAssumptions.contains id) with
      | some id => .error ⟨function, requirement.clause, source, .unacceptedAssumption id⟩
      | none => .ok ()

def checkClause (requirement : Requirement) (facts : FunctionFacts) :
    Except PolicyRefusal Unit :=
  let check := fun {α : Type} => @checkEvidence α requirement facts.name
  match requirement.clause with
  | .noAlloc => check not facts.allocates
  | .noBlocking => check not facts.blocks
  | .noForeignCalls => check not facts.callsForeign
  | .terminates => check id facts.terminates
  | .stackBound => check (fun _ => true) facts.stackBytes
  | .maxStackBytes bytes => check (fun used => used ≤ bytes) facts.stackBytes

private def Evidence.accepted {α : Type} (allowed : List PremiseId) (test : α → Bool) :
    Evidence α → Bool
  | .unknown _ => false
  | .established v premises _ => test v && premises.all allowed.contains

/-- One explicit clause is checked against precisely the corresponding fact, with affirmative
evidence and only explicitly accepted premises. See R-0576 and
docs/decisions.md#decided-project-predictable-policy. -/
def ClauseAccepted (input : Requirement × FunctionFacts) : Prop :=
  let (r, f) := input
  let accepted := fun {α : Type} => @Evidence.accepted α r.acceptableAssumptions
  (match r.clause with
   | .noAlloc => accepted not f.allocates
   | .noBlocking => accepted not f.blocks
   | .noForeignCalls => accepted not f.callsForeign
   | .terminates => accepted id f.terminates
   | .stackBound => accepted (fun _ => true) f.stackBytes
   | .maxStackBytes bytes => accepted (fun used => used ≤ bytes) f.stackBytes) = true

instance (input : Requirement × FunctionFacts) : Decidable (ClauseAccepted input) :=
  inferInstanceAs (Decidable (_ = true))

private theorem checkEvidence_correct {α : Type} (r : Requirement) (f : FnId)
    (test : α → Bool) (e : Evidence α) :
    (checkEvidence r f test e).isOk = e.accepted r.acceptableAssumptions test := by
  cases e with
  | unknown => rfl
  | established v premises source =>
    by_cases h : test v = true
    · simp only [checkEvidence, Evidence.accepted, h, Bool.not_true, Bool.false_eq_true,
        ↓reduceIte, Bool.true_and]
      induction premises with
      | nil => rfl
      | cons p ps ih =>
        by_cases hp : p ∈ r.acceptableAssumptions
        · simpa [List.find?, List.all, hp] using ih
        · simp [List.find?, List.all, hp]
          rfl
    · cases hv : test v <;> simp_all [checkEvidence, Evidence.accepted] <;> rfl

theorem checkClause_correct (r : Requirement) (f : FunctionFacts) :
    (checkClause r f).isOk = true ↔ ClauseAccepted (r, f) := by
  rcases r with ⟨clause, allowed⟩
  cases clause <;> exact iff_of_eq (congrArg (· = true) (checkEvidence_correct _ _ _ _))

def clauseRule : RuleId := ⟨``ClauseAccepted, 1⟩

def PolicyRefusal.ruleId (_ : PolicyRefusal) : RuleId := clauseRule

/-- Project stack-budget policy judgment for `[policy] max-stack-bytes`: `ClauseAccepted`
specialized to `Clause.maxStackBytes`, requiring affirmative stack-bound evidence within the
budget and only explicitly accepted premises. See R-0575, R-0576 and
docs/decisions.md#amendment-2026-12-06-stack-budget. -/
def MaxStackBytesAccepted (input : Nat × List PremiseId × FunctionFacts) : Prop :=
  ClauseAccepted (⟨.maxStackBytes input.1, input.2.1⟩, input.2.2)

instance (input : Nat × List PremiseId × FunctionFacts) :
    Decidable (MaxStackBytesAccepted input) :=
  inferInstanceAs (Decidable (ClauseAccepted _))

theorem checkClause_maxStackBytes_correct (limit : Nat) (allowed : List PremiseId)
    (facts : FunctionFacts) :
    (checkClause ⟨.maxStackBytes limit, allowed⟩ facts).isOk = true ↔
      MaxStackBytesAccepted (limit, allowed, facts) :=
  checkClause_correct ⟨.maxStackBytes limit, allowed⟩ facts

def maxStackBytesPolicyRule : RuleId := ⟨``MaxStackBytesAccepted, 1⟩

/-- The mandatory clauses of R-0576, with an explicit set of permitted premises. Additional
requirements can be conjoined by callers. -/
def predictable (permitted : List PremiseId) : List Requirement :=
  [.noAlloc, .noBlocking, .noForeignCalls].map (fun clause => ⟨clause, permitted⟩)

-- Table schema identities are assigned by the eventual wire schema. Each table is checked
-- independently, even when there is only one supported schema for both.
structure VersionedTable (α : Type) where
  revision : Nat
  value : α
  deriving Repr

structure Tables where
  policy : Option (VersionedTable (List Requirement))
  assumptions : Option (VersionedTable (List PremiseId))
  deriving Repr

inductive TableKind where
  | policy | assumptions
  deriving DecidableEq, Repr

structure VersionRefusal where
  table : TableKind
  received : Nat
  supported : Nat
  deriving DecidableEq, Repr

private def checkVersion {α : Type} (kind : TableKind) (supported : Nat)
    (table : Option (VersionedTable α)) : Except VersionRefusal Unit := do
  if let some entry := table then
    unless entry.revision == supported do
      throw ⟨kind, entry.revision, supported⟩

def Tables.checkVersions (tables : Tables) (policy assumptions : Nat) :
    Except VersionRefusal Unit := do
  checkVersion .policy policy tables.policy
  checkVersion .assumptions assumptions tables.assumptions

private def tableMatches {α : Type} (revision : Nat) (table : Option (VersionedTable α)) : Bool :=
  match table with
  | none => true
  | some entry => entry.revision == revision

/-- Each supplied table has to use its supported schema revision. The revisions are supplied by
the decoder. See R-0589 and docs/decisions.md#decided-project-concrete-toml. -/
def TableVersionsAccepted (input : Tables × Nat × Nat) : Prop :=
  tableMatches input.2.1 input.1.policy && tableMatches input.2.2 input.1.assumptions

instance (input : Tables × Nat × Nat) : Decidable (TableVersionsAccepted input) :=
  inferInstanceAs (Decidable (_ = true))

theorem Tables.checkVersions_correct (tables : Tables) (policy assumptions : Nat) :
    (tables.checkVersions policy assumptions).isOk = true ↔
      TableVersionsAccepted (tables, policy, assumptions) := by
  rcases tables with ⟨p, a⟩
  cases p <;> cases a <;>
    simp only [Tables.checkVersions, checkVersion, TableVersionsAccepted, tableMatches]
  · rfl
  · split <;> simp_all <;> rfl
  · split <;> simp_all <;> rfl
  · split <;> split <;> simp_all <;> rfl

def tableVersionRule : RuleId := ⟨``TableVersionsAccepted, 1⟩

def VersionRefusal.ruleId (_ : VersionRefusal) : RuleId := tableVersionRule

structure AssumptionDiff where
  added : List PremiseId
  removed : List PremiseId
  deriving DecidableEq, Repr

/-- Compare declarations as sets. Moving entries cannot create a change in requirements. -/
def assumptionDiff (previous current : List PremiseId) : AssumptionDiff :=
  ⟨(current.filter (fun id => !previous.contains id)).eraseDups,
   (previous.filter (fun id => !current.contains id)).eraseDups⟩

/-- Assumption diffs compare membership, independent of order and multiplicity. -/
theorem assumptionDiff_mem (previous current : List PremiseId) (id : PremiseId) :
    (id ∈ (assumptionDiff previous current).added ↔ id ∈ current ∧ id ∉ previous) ∧
    (id ∈ (assumptionDiff previous current).removed ↔ id ∈ previous ∧ id ∉ current) := by
  simp [assumptionDiff, and_comm]

end ConcreteSpec.Project

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Certificate` evaluates the language selection in the kernel, so this module realizes the
-- equation lemmas of its definitions, once, so every importer shares one realization.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.LanguagePinAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.LanguageRulesVersion.ofCanonical?._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.LanguageRulesVersion.ofCanonical?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.decimalComponent?._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.decimalComponent?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.decimalComponent?.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.instDecidableEqLanguageRulesVersion.decEq.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.instDecidableEqLanguageRulesVersion.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.instDecidableLanguagePinAccepted._aux_2.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.instDecidableLanguagePinAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.selectLanguage.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.selectLanguage.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.checkClause.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.ClauseAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.MaxStackBytesAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.maxStackBytesPolicyRule.eq_1
