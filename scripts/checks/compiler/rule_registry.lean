import ConcreteSpec.Spec.Slice0Layout
import Concrete.Driver.Registry

open Concrete ConcreteSpec.Core
open ConcreteSpec.Project
open Slice0Layout

private def span : ConcreteSpec.Surface0.Span := ⟨0, 1, 1, 1, ⟨0⟩⟩
private def refusal : Refusal := .source (.surface (.unreachable span))
example : ((refusal.diagnostic ``Slice0Rules.ReachableBody).map (fun d => d.rule.val.name)) =
    some ``Slice0Rules.ReachableBody := by decide
example : (refusal.diagnostic `unregistered).isNone = true := by decide
example : (refusal.diagnosticAt ⟨`unregistered, 1⟩).isNone = true := by decide
example : (refusal.diagnosticAt ⟨``Slice0Rules.ReachableBody, 2⟩).isNone = true := by decide
example : (refusal.diagnosticAt ⟨``Slice0Rules.ReachableBody, 1⟩).isSome = true := by decide

example : (refusal.diagnostic ``Slice0Rules.Lexed).isNone = true := by decide
example : (refusal.diagnosticAt ⟨``Slice0Rules.Lexed, 2⟩).isNone = true := by decide

example : ((Refusal.source (.lexical (.encoding .nul) span)).diagnostic ``Slice0Rules.Lexed).isSome =
    true := by decide

example : ((Refusal.source (.lexical (.encoding .nul) span)).diagnosticAt ⟨``Slice0Rules.Lexed, 1⟩).isNone =
    true := by decide
example : (refusal.diagnosticAt ⟨``Slice0Rules.UnreservedLocal, 2⟩).isNone = true := by decide
example : (refusal.diagnosticAt ⟨``Slice0Rules.UnreservedLocal, 1⟩).isNone = true := by decide

example : ((Refusal.source (.lexical (.digitLimit 1024) span)).diagnostic ``Slice0Rules.WithinLimit).isSome =
    true := by decide
example : ((Refusal.source (.lexical (.digitLimit 1024) span)).diagnostic ``Slice0Rules.Lexed).isNone =
    true := by decide

example : ((Refusal.manifest .size).diagnosticAt Manifest.sizeRule).isSome = true :=
  by decide
example : ((Refusal.manifest .size).diagnostic ``Manifest.SizeAccepted).isSome = true :=
  by decide
example : ((Refusal.manifest .size).diagnosticAt {Manifest.sizeRule with rev := 2}).isNone =
    true := by decide
example : ((Refusal.manifest .size).diagnosticAt Manifest.depthRule).isNone = true :=
  by decide
example : ((Refusal.manifest (.schema (.unknown (.table ["assumptions"]) ⟨1, 12⟩))).diagnosticAt
    Manifest.sizeRule).isNone = true := by decide
-- The slice 0 schema refusals cite their own rules, and a redefinition cites the syntax rule.
example : ((Refusal.manifest (.schema (.unknown (.key ["budgets", "x"]) ⟨10, 11⟩))).diagnosticAt
    Manifest.schemaItemRule).isSome = true := by decide
example : ((Refusal.manifest (.schema (.ssaWorkTicks (.integer 0) ⟨27, 28⟩))).diagnosticAt
    Manifest.ssaWorkTicksRule).isSome = true := by decide
example : ((Refusal.manifest (.schema (.maxStackBytes (.integer 0) ⟨26, 27⟩))).diagnosticAt
    Manifest.maxStackBytesRule).isSome = true := by decide
example : ((Refusal.stackBudget "LCB" (.exceeds 64) 32 ⟨40, 55⟩).diagnosticAt
    ConcreteSpec.Project.clauseRule).isSome = true := by decide
example : ((Refusal.stackBudget "LCB" (.exceeds 64) 32 ⟨40, 55⟩).diagnostic
    ``ConcreteSpec.Project.ClauseAccepted).isSome = true := by decide
example : ((Refusal.manifest (.schema (.languageRulesVersion (.string "0.01") ⟨25, 31⟩))).diagnosticAt
    Manifest.languageRulesVersionValueRule).isSome = true := by decide
example : ((Refusal.manifest (.invalid (.redefined ["budgets"] ⟨11, 18⟩))).diagnosticAt
    Manifest.syntaxRule).isSome = true := by decide
example : ((Refusal.manifest (.languagePin .missing ⟨0, 0⟩)).diagnosticAt
    ConcreteSpec.Project.languagePinRule).isSome = true := by decide
example : ((Refusal.manifest (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩)).diagnosticAt
    ConcreteSpec.Project.languagePinRule).isSome = true := by decide

-- The changed judgments have new live revisions. Older diagnostics remain identifiable.
example : Slice0Rules.AdmittedProduction .endDecls ∧
    ¬ Manifest.DepthAccepted "[a.b.c.d.e.f.g.h.i.j.k.l.m.n.o.p]\nx = \"oops" := by
  cbv <;> decide

example : (validateRule ⟨``Slice0Rules.AdmittedProduction, 3⟩).isSome ∧
    (validateRule ⟨``Slice0Rules.AdmittedProduction, 2⟩).isNone := by decide
-- The depth rule reaches array-of-tables headers and containers after floats from revision 3.
example : (validateRule ⟨``Manifest.DepthAccepted, 3⟩).isSome ∧
    (validateRule ⟨``Manifest.DepthAccepted, 2⟩).isNone ∧
    (validateRule ⟨``Manifest.DepthAccepted, 1⟩).isNone := by decide
example : ⟨``Slice0Rules.AdmittedProduction, 2⟩ ∈ retiredRuleIds ∧
    ⟨``Manifest.DepthAccepted, 1⟩ ∈ retiredRuleIds ∧
    ⟨``Manifest.DepthAccepted, 2⟩ ∈ retiredRuleIds := by decide
-- The schema rule's accepted paths changed with the language-rules pin (2026-12-06), it judges
-- arrays of tables from revision 3, and from revision 4 (Amendment 2026-12-06) it knows the staged
-- policy table: `policy.max-stack-bytes` at the compiler's stage, every key at slice 1's.
example : (validateRule ⟨``Manifest.SchemaItemKnown, 4⟩).isSome ∧
    (validateRule ⟨``Manifest.SchemaItemKnown, 3⟩).isNone ∧
    (validateRule ⟨``Manifest.SchemaItemKnown, 2⟩).isNone ∧
    (validateRule ⟨``Manifest.SchemaItemKnown, 1⟩).isNone ∧
    ⟨``Manifest.SchemaItemKnown, 1⟩ ∈ retiredRuleIds ∧
    ⟨``Manifest.SchemaItemKnown, 2⟩ ∈ retiredRuleIds ∧
    ⟨``Manifest.SchemaItemKnown, 3⟩ ∈ retiredRuleIds ∧
    (validateRule ⟨``Manifest.MaxStackBytesAccepted, 1⟩).isSome ∧
    (validateRule ⟨``ConcreteSpec.Project.ClauseAccepted, 1⟩).isSome ∧
    (registeredRules.filter (fun r =>
      match r.name with | .str _ s => s == "MaxStackBytesAccepted" | _ => false)).length = 1 := by decide
-- The syntax rule accepts every TOML 1.0.0 integer form from revision 2 (2026-12-06), and the whole
-- TOML 1.0.0 grammar (floats, date-times, arrays of tables) from revision 3.
example : (validateRule ⟨``Manifest.SyntaxAccepted, 3⟩).isSome ∧
    (validateRule ⟨``Manifest.SyntaxAccepted, 2⟩).isNone ∧
    (validateRule ⟨``Manifest.SyntaxAccepted, 1⟩).isNone ∧
    ⟨``Manifest.SyntaxAccepted, 1⟩ ∈ retiredRuleIds ∧
    ⟨``Manifest.SyntaxAccepted, 2⟩ ∈ retiredRuleIds := by decide
-- The pin selects the whole manifest schema, so per-table schema revisions are retired without a
-- successor (converged pin design, item 2).
example : (validateRule ⟨`ConcreteSpec.Project.TableVersionsAccepted, 1⟩).isNone ∧
    ⟨`ConcreteSpec.Project.TableVersionsAccepted, 1⟩ ∈ retiredRuleIds ∧
    (referenceRule `ConcreteSpec.Project.TableVersionsAccepted).isNone := by decide

-- A literal-range or generic admission example cannot stand in for OWN-5.
example : ((rulesForSlice ⟨0⟩).getD []).any
    (fun rule => rule.val.name == `ConcreteSpec.Core.Slice0Rules.LocalsUsed) = true := by decide

-- Slice 1's additions, pinned to their literal declaration names and revisions, never compared
-- against the constant supplying them: dropping or re-revising one fails here. Slice 1's coverage
-- claim is cumulative, and slice 0's examples alone leave exactly these additions unexercised.
example :
    let additions : List RuleId :=
      [⟨`ConcreteSpec.Core.OwnershipRule.FreshBinder, 1⟩, ⟨`ConcreteSpec.Core.OwnershipRule.FreshPattern, 1⟩,
       ⟨`ConcreteSpec.Core.OwnershipRule.ReadAllowed, 1⟩, ⟨`ConcreteSpec.Core.OwnershipRule.ReturnDischarged, 1⟩,
       ⟨`ConcreteSpec.WildcardPermitted, 1⟩, ⟨`ConcreteSpec.AbortReady, 1⟩, ⟨`ConcreteSpec.ProgramPermitted, 1⟩,
       ⟨`ConcreteSpec.Surface1.StructDeclared, 1⟩, ⟨`ConcreteSpec.Project.LanguagePinAccepted, 1⟩,
       ⟨`ConcreteSpec.Project.Manifest.LanguageRulesVersionValueAccepted, 1⟩,
       ⟨`ConcreteSpec.Project.ClauseAccepted, 1⟩,
       ⟨`ConcreteSpec.Project.Manifest.PolicyClauseValueAccepted, 1⟩,
       ⟨`ConcreteSpec.Project.Manifest.MaxStackBytesAccepted, 1⟩]
    slice1Rules = additions ∧
    ((rulesForSlice ⟨1⟩).getD []).map (·.val) = slice0Rules ++ additions ∧
    ((missingRules ⟨1⟩ ((rulesForSlice ⟨0⟩).getD [])).getD []).map (·.val) = additions := by
  decide

private def storageFacts (profile : Profile) (ty : IntTy) : Option (Nat × Nat × ByteOrder) :=
  match query profile (.integer ty) with
  | some (.stored storage) => some (storage.byteSize, storage.align, storage.byteOrder)
  | _ => none

example : [.i8, .u8, .i16, .u16, .i32, .u32, .i64, .u64].map
    (storageFacts linuxX8664Profile) =
    [some (1, 1, .little), some (1, 1, .little),
     some (2, 2, .little), some (2, 2, .little),
     some (4, 4, .little), some (4, 4, .little),
     some (8, 8, .little), some (8, 8, .little)] := rfl

-- A valid small profile with distinct byte order and ABI alignment.
private def smallProfile : Profile where
  target := { linuxX8664 with
    addrBits := 16
    ptrSize := 2
    ptrAlign := 2
    maxObject := 4
    byteOrder := .big }
  wellFormed := by decide
  intAlign := fun ty => min 2 ty.byteSize
  intAlignPow2 := by intro ty; cases ty <;> decide
  intSizeAligned := by intro ty; cases ty <;> decide

example : storageFacts smallProfile .u32 = some (4, 2, .big) := rfl
example : query smallProfile (.integer .u64) = none := rfl
example : query smallProfile .logical = some .logical := rfl
example : (query smallProfile .logical).map Layout.byteSize = some 0 := rfl

-- The location belongs to the original path bytes, including an empty boundary.
private def pathWitness (path : String) (rule : RuleId) : Option (Nat × Nat × Bool) := do
  let .error (failure@(.path r)) := Concrete.Stages.Input.parsePath path | none
  let loc := r.violation.location
  return (loc.offset, loc.stop, (failure.diagnosticAt rule).isSome)

example : pathWitness "a b.con" ⟨``SourcePath.NoSpaces, 1⟩ = some (1, 7, true) ∧
    pathWitness "a b.con" ⟨``SourcePath.NoReservedStem, 1⟩ = some (1, 7, false) ∧
    pathWitness "con.con" ⟨``SourcePath.NoReservedStem, 1⟩ = some (0, 7, true) ∧
    pathWitness "" ⟨``SourcePath.Nonempty, 1⟩ = some (0, 0, true) := by
  with_unfolding_all exact ⟨rfl, rfl, rfl, rfl⟩

-- Backend policy rules are pinned to their literal declaration names and literal
-- revision 1, never compared against the constants supplying the IDs.
open BackendPolicy in
example :
    BackendPolicy.rules =
      [⟨`ConcreteSpec.Core.BackendPolicy.IntWidthSupported, 1⟩,
       ⟨`ConcreteSpec.Core.BackendPolicy.OperationSupported, 1⟩,
       ⟨`ConcreteSpec.Core.BackendPolicy.StorageFormSupported, 1⟩,
       ⟨`ConcreteSpec.Core.BackendPolicy.CallSupported, 1⟩] ∧
    (registeredRules.filter (·.name == `ConcreteSpec.Core.BackendPolicy.IntWidthSupported)).map (·.rev) = [1] ∧
    (registeredRules.filter (·.name == `ConcreteSpec.Core.BackendPolicy.OperationSupported)).map (·.rev) = [1] ∧
    (registeredRules.filter (·.name == `ConcreteSpec.Core.BackendPolicy.StorageFormSupported)).map (·.rev) = [1] ∧
    (registeredRules.filter (·.name == `ConcreteSpec.Core.BackendPolicy.CallSupported)).map (·.rev) = [1] ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.IntWidthSupported, 1⟩).isSome ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.IntWidthSupported, 2⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.IntWidthSupported, 3⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.OperationSupported, 1⟩).isSome ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.OperationSupported, 2⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.OperationSupported, 3⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.StorageFormSupported, 1⟩).isSome ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.StorageFormSupported, 2⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.StorageFormSupported, 3⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.CallSupported, 1⟩).isSome ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.CallSupported, 2⟩).isNone ∧
    (validateRule ⟨`ConcreteSpec.Core.BackendPolicy.CallSupported, 3⟩).isNone ∧
    checkFeature (Profile.lcb .x86_64Linux) (.intWidth .u8) = .ok () ∧
    checkFeature (Profile.llvm .x86_64Linux) (.intWidth .u32) = .ok () ∧
    checkFeature (Profile.lcb .x86_64Linux) (.intWidth .u32) =
      .error ⟨`ConcreteSpec.Core.BackendPolicy.IntWidthSupported, 1⟩ ∧
    checkFeature (Profile.lcb .x86_64Linux) (.operation .addWithOverflow) = .ok () ∧
    checkFeature (Profile.lcb .x86_64Linux) (.operation (.arithmetic (.plain .div))) =
      .error ⟨`ConcreteSpec.Core.BackendPolicy.OperationSupported, 1⟩ ∧
    checkFeature (Profile.lcb .x86_64Linux) (.storage .registerOnly) = .ok () ∧
    checkFeature (Profile.llvm .x86_64Linux) (.storage .load) =
      .error ⟨`ConcreteSpec.Core.BackendPolicy.StorageFormSupported, 1⟩ ∧
    checkFeature (Profile.lcb .aarch64Macos) (.call .unreachableCall) = .ok () ∧
    checkFeature (Profile.lcb .aarch64Macos) (.call .reachableInternalCall) =
      .error ⟨`ConcreteSpec.Core.BackendPolicy.CallSupported, 1⟩ := by
  decide

-- Source encoding controls: CR / CRLF is valid whitespace on both routes, whereas
-- raw NUL, raw BOM (U+FEFF) and invalid UTF-8 fail with Slice0Rules.Lexed@2.
private def crlfSource : ByteArray := "fn main() -> u8 {\r\n  return 42;\r\n}\r\n".toUTF8
private def bomSource : ByteArray := "\uFEFFfn main() -> u8 { return 42; }".toUTF8
private def nulSource : ByteArray := ByteArray.mk (#[0] ++ "fn main() -> u8 { return 42; }".toUTF8.data)
private def badUtf8Source : ByteArray := ByteArray.mk (#[0xFF] ++ "fn main() -> u8 { return 42; }".toUTF8.data)

private abbrev lcbProfile : Concrete.Interfaces.Profile :=
  Concrete.Driver.productionProfile .lcb .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes

/-- The run of `concrete build`'s pipeline on `bytes` as `main.con`, with its refusal map. -/
private def driverRun (route : Concrete.Interfaces.Route) (bytes : ByteArray) :=
  Concrete.Driver.loadRun .lcb (Concrete.Driver.production lcbProfile) route "main.con" bytes

example :
    (driverRun .checked crlfSource).isOk = true ∧
    (driverRun .unchecked crlfSource).isOk = true ∧
    driverRun .checked bomSource = .error (.source (.lexical (.encoding .bom) ⟨0, 3, 1, 1, ⟨0⟩⟩)) ∧
    driverRun .checked nulSource = .error (.source (.lexical (.encoding .nul) ⟨0, 1, 1, 1, ⟨0⟩⟩)) ∧
    driverRun .checked badUtf8Source =
      .error (.source (.lexical (.encoding .tooLarge) ⟨0, 1, 1, 1, ⟨0⟩⟩)) :=
  ⟨Concrete.Driver.KernelEval.load_ok_of_sparse (by decide +kernel),
    Concrete.Driver.KernelEval.load_ok_of_sparse (by decide +kernel),
    Concrete.Driver.KernelEval.load_refusal_of_sparse (by decide +kernel),
    Concrete.Driver.KernelEval.load_refusal_of_sparse (by decide +kernel),
    Concrete.Driver.KernelEval.load_refusal_of_sparse (by decide +kernel)⟩
