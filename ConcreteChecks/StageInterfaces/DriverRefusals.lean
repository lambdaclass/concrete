import Concrete.Driver.Registry

/-!
Refusal controls on the pipeline `concrete build` runs (`Concrete.Driver.run` on the
production bundle), ported from the pre-cutover `Stages.compile` and `Stages.unchecked`
controls. The kernel evaluates the lexer and every stage after the parser; the parser run
comes from the certified sparse engine (`Driver.KernelEval.run_of_sparse`).
-/

namespace ConcreteChecks.StageInterfaces.DriverRefusals

open Concrete Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

/-- A single-file project holding the UTF-8 bytes of `text` as `main.con`, read through
`ByteArray.data` as `Stages.Input.load` reads a file's bytes (`Parse.sourceOfBytes`). The kernel
reduces `ByteArray.data` in linear time; `ByteArray.toList` is defined by well-founded recursion,
and a kernel check that reduced it on a 1053-byte text peaked at about 10 GiB. -/
def sourceOf (text : String) : Source := Parse.sourceOfBytes text.toUTF8

abbrev profile : Profile := Driver.productionProfile .lcb .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes

/-- The CLI refusal of the production run on `route`. -/
def refusal (route : Route) (text : String) : Except Refusal (BackendOutput profile) :=
  (Driver.run (Driver.production profile) route (sourceOf text)).mapError (Driver.Failure.toRefusal .lcb)

/-- The checked route refuses at a fixed source location, and the refusal cites exactly one rule. -/
def ExactRefusal (text : String) (rule : RuleId) (span : ConcreteSpec.Surface0.Span) : Prop :=
  ∃ cause, refusal .checked text = .error (.source cause) ∧
    cause.primary = surfaceFileSpan span ∧
    ∀ candidate, ((Refusal.source cause).diagnosticAt candidate).isSome = true ↔ candidate = rule

private def exactRefusalSparse (text : String) (rule : RuleId) (span : ConcreteSpec.Surface0.Span) :
    Bool :=
  match Driver.KernelEval.refusalSparse .lcb (Driver.production profile) .checked (sourceOf text) with
  | some (some (.source cause)) => cause.primary == surfaceFileSpan span && cause.rule == rule
  | _ => false

private theorem exactRefusal_of_sparse {text : String} {rule : RuleId}
    {span : ConcreteSpec.Surface0.Span} (h : exactRefusalSparse text rule span = true) :
    ExactRefusal text rule span := by
  unfold exactRefusalSparse at h
  split at h
  · rename_i cause sparse
    simp only [Bool.and_eq_true, beq_iff_eq] at h
    refine ⟨cause, Driver.KernelEval.refusal_of_sparse sparse, h.1, ?_⟩
    intro candidate
    rw [Refusal.source_diagnosticAt_iff, h.2]
  · cases h

example : ExactRefusal r"fn main() -> u8 { let _: u8 = 1; abort(); }"
    ⟨``Slice0Rules.AdmittedProduction, 3⟩ ⟨22, 23, 1, 23, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

example : ExactRefusal r"fn main() -> u8 { let Option: u8 = 1; return Option; }"
    ⟨``Slice0Rules.UnreservedLocal, 2⟩ ⟨22, 28, 1, 23, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

example : ExactRefusal r"fn main() -> u8 { let x: u8 = 1; let x: u8 = 2; return x; }"
    ⟨``Slice0Rules.FreshLocal, 1⟩ ⟨37, 38, 1, 38, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

-- Stage-order surface preparation checks surface rules left-to-right before Core runs.
example : ExactRefusal r"fn main() -> u8 { let x: u8 = 256; let Option: u8 = 1; return x; }"
    ⟨``Slice0Rules.UnreservedLocal, 2⟩ ⟨39, 45, 1, 40, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

example : ExactRefusal r"fn main() -> u8 { return (256 + missing); }"
    ⟨``Slice0Rules.LocalBound, 1⟩ ⟨32, 39, 1, 33, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

example : ExactRefusal r"fn main() -> u8 { return 256 + (255 + 1); }"
    ⟨``Slice0Rules.LiteralTyped, 1⟩ ⟨25, 28, 1, 26, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

/-- Transport through both registered routes and the parser entry that owns the boundary
between lexical and syntactic recognition. -/
def BothRoutesRefuse (text : String) (cause : RefusalCause) (rule : RuleId) : Prop :=
  Parse.parseBytes text.toUTF8 = .error (.source cause) ∧
    refusal .checked text = .error (.source cause) ∧
    refusal .unchecked text = .error (.source cause) ∧
    cause.rule = rule

private theorem bothRoutesRefuse_of_sparse {text : String} {cause : RefusalCause} {rule : RuleId}
    (hp : Parse.KernelEval.exceptError
      (Parse.KernelEval.parseForDriverSparse (Parse.sourceOfBytes text.toUTF8)) = some (.source cause))
    (hc : Driver.KernelEval.refusalSparse .lcb (Driver.production profile) .checked (sourceOf text) =
      some (some (.source cause)))
    (hu : Driver.KernelEval.refusalSparse .lcb (Driver.production profile) .unchecked (sourceOf text) =
      some (some (.source cause)))
    (hr : cause.rule = rule) :
    BothRoutesRefuse text cause rule :=
  ⟨Parse.KernelEval.parseBytes_eq_error_of_sparse hp, Driver.KernelEval.refusal_of_sparse hc,
    Driver.KernelEval.refusal_of_sparse hu, hr⟩

example : BothRoutesRefuse r"fn main() -> u8 { let x: u8 = 1; let x {} = x; return 0; }"
    (.parser .outsideProduction ⟨39, 40, 1, 40, ⟨0⟩⟩) ⟨``Slice0Rules.AdmittedProduction, 3⟩ :=
  bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl

example : BothRoutesRefuse r"fn main() -> u8 { let Option {} = 1; return 0; }"
    (.parser .outsideProduction ⟨29, 30, 1, 30, ⟨0⟩⟩) ⟨``Slice0Rules.AdmittedProduction, 3⟩ :=
  bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl

-- Stage order (docs/decisions.md#decided-2026-11-28-refusal-precedence): the parser runs before
-- Core checking on both routes, so both report AdmittedProduction@3 on abort() rather than
-- checked arithmetic overflow.
example : BothRoutesRefuse r"fn main() -> u8 { let x: u8 = 255 + 1; abort(); }"
    (.parser .outsideProduction ⟨39, 44, 1, 40, ⟨0⟩⟩) ⟨``Slice0Rules.AdmittedProduction, 3⟩ :=
  bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl

-- Stage-order refusal precedence controls across lexer, parser, surface preparation and Core.
example :
    BothRoutesRefuse r"fn main() -> u8 { return ; @ }"
      (.lexical .character ⟨27, 28, 1, 28, ⟨0⟩⟩) ⟨``Slice0Rules.Lexed, 2⟩ ∧
    BothRoutesRefuse r"fn main() -> u8 { return ; }"
      (.parser .unexpectedToken ⟨25, 26, 1, 26, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    BothRoutesRefuse r"fn main() -> u8 { return missing }"
      (.parser .unexpectedToken ⟨33, 34, 1, 34, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    BothRoutesRefuse r"fn main() -> u8 { return 255 + 1 @ }"
      (.lexical .character ⟨33, 34, 1, 34, ⟨0⟩⟩) ⟨``Slice0Rules.Lexed, 2⟩ ∧
    BothRoutesRefuse r"fn main() -> u8 { return 255 + 1 }"
      (.parser .unexpectedToken ⟨33, 34, 1, 34, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    BothRoutesRefuse r"fn main() -> u8 { let Option {} = 1 }"
      (.parser .unexpectedToken ⟨36, 37, 1, 37, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    BothRoutesRefuse r"fn main() -> u8 { let Option {} = 1"
      (.parser .unexpectedEnd ⟨35, 35, 1, 36, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    BothRoutesRefuse r"let Option {} = 1"
      (.parser .unexpectedToken ⟨0, 3, 1, 1, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ :=
  ⟨bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothRoutesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl⟩

-- Complete neighbors advance past lexing and parsing to surface preparation or Core checking,
-- and the accepted ones run the whole registered chain.
example :
    let missingCause : RefusalCause := .surface (.unknownLocal "missing" ⟨25, 32, 1, 26, ⟨0⟩⟩)
    refusal .checked r"fn main() -> u8 { return missing; }" = .error (.source missingCause) ∧
    refusal .unchecked r"fn main() -> u8 { return missing; }" = .error (.source missingCause) ∧
    missingCause.rule = ⟨``Slice0Rules.LocalBound, 1⟩ ∧
    ExactRefusal r"fn main() -> u8 { return 255 + 1; }"
      ⟨``Slice0Rules.AdditionFits, 1⟩ ⟨29, 30, 1, 30, ⟨0⟩⟩ ∧
    (Driver.run (Driver.production profile) .unchecked
      (sourceOf r"fn main() -> u8 { return 255 + 1; }")).isOk = true ∧
    (Driver.run (Driver.production profile) .checked (sourceOf r"fn main() -> u8 { return (42); }")).isOk = true ∧
    (Driver.run (Driver.production profile) .unchecked
      (sourceOf r"fn main() -> u8 { return (42); }")).isOk = true :=
  ⟨Driver.KernelEval.refusal_of_sparse (by decide +kernel),
    Driver.KernelEval.refusal_of_sparse (by decide +kernel), rfl,
    exactRefusal_of_sparse (by decide +kernel),
    Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel),
    Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel),
    Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)⟩

-- Source binder rules must be enforced before the spelling disappears from Core.
example : refusal .unchecked r"fn main() -> u8 { let main: u8 = 42; return main; }" =
    .error (.source (.surface (.reservedBinder "main" ⟨22, 26, 1, 23, ⟨0⟩⟩))) :=
  Driver.KernelEval.refusal_of_sparse (by decide +kernel)

example : refusal .unchecked r"fn main() -> u8 { let x: u8 = 42; return 0; }" =
    .error (.source (.core .slice0 ⟨⟨0⟩, 34, 43, 1, 35⟩ [(⟨"binding"⟩, ⟨⟨0⟩, 22, 23, 1, 23⟩)]
      (.atPosition 1 .operation (.unusedBinding ⟨0⟩)))) :=
  Driver.KernelEval.refusal_of_sparse (by decide +kernel)

private def overflowText (comment : String) : String :=
  comment ++ "\n" ++ r#"fn main() -> u8 { return 200 + 56; }"#

private def uncheckedRun (text : String) : Option (Except Driver.Failure (LCBInput profile)) :=
  Driver.KernelEval.runSparse (Driver.production profile) .unchecked (sourceOf text)

/-- The trap kind and resolved diagnostic site of each entry: what the runtime input and the
LLVM launcher render. -/
private def rendered (project : Project) (sites : TrapTable) :
    List (TrapKind × Option ConcreteSpec.Transition.DiagnosticSite) :=
  sites.toList.map fun (entry : TrapEntry) => (entry.kind, runtimeSite project entry.origin)

private def trapSitesSparse : Bool :=
  match uncheckedRun (overflowText "// x"), uncheckedRun (overflowText "// longer") with
  | some (.ok a), some (.ok b) =>
    a.sites.map (·.origin) != b.sites.map (·.origin) &&
      rendered (sourceOf (overflowText "// x")).project a.sites ==
        rendered (sourceOf (overflowText "// longer")).project b.sites
  | _, _ => false

/-- Changing a comment moves the trap origin recorded in the trap table, while every rendered
trap (kind and resolved file, line and column) stays the same. -/
example : ∃ a b : LCBInput profile,
    Driver.run (Driver.production profile) .unchecked (sourceOf (overflowText "// x")) = .ok a ∧
    Driver.run (Driver.production profile) .unchecked (sourceOf (overflowText "// longer")) = .ok b ∧
    a.sites ≠ b.sites ∧
    rendered (sourceOf (overflowText "// x")).project a.sites =
      rendered (sourceOf (overflowText "// longer")).project b.sites := by
  have h : trapSitesSparse = true := by decide +kernel
  unfold trapSitesSparse at h
  split at h
  · rename_i a b ha hb
    simp only [Bool.and_eq_true, bne_iff_ne, ne_eq, beq_iff_eq] at h
    exact ⟨a, b, Driver.KernelEval.run_of_sparse ha, Driver.KernelEval.run_of_sparse hb,
      fun same => h.1 (by rw [same]), h.2⟩
  · cases h

/-- A profile whose BIR frame-slot bound is below the single slot of `20 + 22`. -/
private abbrev noSlotProfile : Profile := { profile with maxBIRSlots := 0 }

/-- The registered build refuses a program needing more BIR frame slots than the profile allows,
and the CLI names the bound "BIR slots" with the measured and allowed counts; the same source
builds under the production profile, so the refusal comes from the slot bound alone. -/
example : (Driver.run (Driver.production noSlotProfile) .checked
      (sourceOf r"fn main() -> u8 { return 20 + 22; }")).mapError (Driver.Failure.toRefusal .lcb) =
      .error (.backendResource "LCB" "BIR slots" 1 0) ∧
    (Driver.run (Driver.production profile) .checked
      (sourceOf r"fn main() -> u8 { return 20 + 22; }")).isOk = true :=
  ⟨Driver.KernelEval.refusal_of_sparse (by decide +kernel),
    Driver.KernelEval.ok_of_sparse (backend := .lcb) (by decide +kernel)⟩

/-- The LLVM production profile `concrete build --backend llvm` uses on the same target. -/
abbrev llvmProfile : Profile := Driver.productionProfile .llvm .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes

/-- The LLVM profile with a BIR frame-slot bound below the single slot of `20 + 22`. -/
private abbrev noSlotLLVMProfile : Profile := { llvmProfile with maxBIRSlots := 0 }

/-- The LLVM counterpart: the registered build at the LLVM profile refuses the same program,
and the CLI's LLVM refusal names backend "LLVM", the bound "BIR slots" and the measured and
allowed counts; the same source builds under the LLVM production profile. -/
example : (Driver.run (Driver.production noSlotLLVMProfile) .checked
      (sourceOf r"fn main() -> u8 { return 20 + 22; }")).mapError (Driver.Failure.toRefusal .llvm) =
      .error (.backendResource "LLVM" "BIR slots" 1 0) ∧
    (Driver.run (Driver.production llvmProfile) .checked
      (sourceOf r"fn main() -> u8 { return 20 + 22; }")).isOk = true :=
  ⟨Driver.KernelEval.refusal_of_sparse (by decide +kernel),
    Driver.KernelEval.ok_of_sparse (backend := .llvm) (by decide +kernel)⟩

end ConcreteChecks.StageInterfaces.DriverRefusals
