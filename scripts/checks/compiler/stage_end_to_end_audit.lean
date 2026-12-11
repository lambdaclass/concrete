import Concrete.Interfaces.Pipeline
import ConcreteChecks.SemanticBinders
import Lean.Elab.Command
import Lean.Meta

-- The Slice 0 source-to-Core edge is proved outside the sealed import closure.
-- Concrete.registeredSlice0Parsed_refines links the parse tree to Core through
-- elaboration, eligibility and typing. Concrete.Slice0EndToEnd.registered_refines composes it
-- through behaviorTrans with the downstream registered stages to the emitted LCB output.
-- ConcreteChecks.StageInterfaces.Frontend.SourceCore exercises the Core refinement.

namespace EndToEndAudit
open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Lean Meta Elab Command

-- Ties the audited field to the actual premise of the composition theorem.
example {A R B : Type} (edge : Stage A R B) :
    edge.Trusted = (∀ a b, edge.inputInvariant a → Concrete.Contracts.Graph edge.run a b →
      edge.trust a b) := rfl

example {A : Type} : (Pipeline.done (A := A)).Trusted = True := rfl

example {A R B C : Type} (edge : Stage A R B) (rest : Pipeline B C) :
    (Pipeline.next edge rest).Trusted = (edge.Trusted ∧ rest.Trusted) := rfl

example {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (memory : Memory (sliceLoweringLanguage slice) profile) (failure : StageFailure) :
    (registry passes).buildSSA.refusal memory failure =
      ((∃ b, failure = .resource b ∧ b.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧
        b.limit = profile.maxSSAWork ∧ b.limit < b.measured) ∨
        (∃ rule site, failure = .validationFailed rule site) ∨
        (failure = .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩ ∧
          memory.SSAResidualChecksSupported = false)) := rfl

/-- Every stage in a prefix pipeline carries direct/validator evidence and trivial trust. -/
private inductive DirectPrefix : {A B : Type} → Pipeline A B → Prop
  | done {A : Type} : DirectPrefix (.done : Pipeline A A)
  | next {A R B C : Type} {edge : Stage A R B} {rest : Pipeline B C} :
      (edge.kind = .directProof ∨ edge.kind = .provedValidator) →
      edge.trust = (fun _ _ => True) →
      DirectPrefix rest →
      DirectPrefix (.next edge rest)

/-- Read the trust field on the composed edges. The final constructor fixes
both the BIR input and the profile-selected backend output at this slice and profile. -/
private inductive FixedTrust (slice : Slice) (profile : Profile) :
    {A B : Type} → Pipeline A B → Prop
  | llvm {target maxSlots maxStack maxWork}
      {edge : Stage (BIR (sliceLoweringLanguage slice) ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)
        StageFailure (BackendOutput ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)} :
      profile = ⟨.llvm, target, maxSlots, maxStack, maxWork⟩ →
      edge.kind = .namedPremise "P_print" →
      edge.trust = @P_print (sliceLanguage slice) (sliceLoweringLanguage slice)
        ⟨.llvm, target, maxSlots, maxStack, maxWork⟩ →
      FixedTrust slice profile (.next edge .done)
  | lcb {target maxSlots maxStack maxWork}
      {edge : Stage (BIR (sliceLoweringLanguage slice) ⟨.lcb, target, maxSlots, maxStack, maxWork⟩)
        StageFailure (BackendOutput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩)} :
      profile = ⟨.lcb, target, maxSlots, maxStack, maxWork⟩ →
      edge.kind = .directProof →
      edge.trust = (fun _ _ => True) →
      FixedTrust slice profile (.next edge .done)
  | step {A R B C} {edge : Stage A R B} {rest : Pipeline B C} :
      (edge.kind = .directProof ∨ edge.kind = .provedValidator) →
      edge.trust = (fun _ _ => True) → FixedTrust slice profile rest →
      FixedTrust slice profile (.next edge rest)

private theorem fixedTrust_append {slice : Slice} {profile : Profile} {A B C : Type}
    {first : Pipeline A B} {second : Pipeline B C}
    (h1 : DirectPrefix first) (h2 : FixedTrust slice profile second) :
    FixedTrust slice profile (pipelineAppend first second) := by
  induction h1 with
  | done => exact h2
  | next hk ht _ ih => exact .step hk ht (ih h2)

private theorem directPrefix_foldPasses {slice : Slice} {profile : Profile} {k : IRPoint}
    (ps : List (IRPass (sliceLoweringLanguage slice) profile k)) :
    DirectPrefix (foldPasses (language := sliceLanguage slice) ps) := by
  induction ps with
  | nil => exact .done
  | cons _ _ ih => exact .next (Or.inr rfl) rfl ih

private theorem directPrefix_foldMeteredPasses {slice : Slice} {profile : Profile}
    (ps : List (MeteredPass (sliceLoweringLanguage slice) profile)) :
    DirectPrefix (foldMeteredPasses (language := sliceLanguage slice) ps) := by
  induction ps with
  | nil => exact .done
  | cons _ _ ih => exact .next (Or.inr rfl) rfl ih

example (slice : Slice) (profile : Profile) (passes : Passes slice profile) (route : Route) :
    FixedTrust slice profile (Registry.pipeline passes route).pipeline := by
  obtain ⟨backend, target, slots, bytes, maxWork⟩ := profile
  cases route <;> cases backend <;>
    repeat' first
      | exact FixedTrust.llvm rfl rfl rfl
      | exact FixedTrust.lcb rfl rfl rfl
      | apply FixedTrust.step (Or.inl rfl) rfl
      | apply FixedTrust.step (Or.inr rfl) rfl
      | apply fixedTrust_append (directPrefix_foldPasses _)
      | apply fixedTrust_append (directPrefix_foldMeteredPasses _)

-- Existing negative controls (preserved across the freeze schema upgrade).
private abbrev Model := CoreLanguage

private def plantedStatement (profile : Profile) (passes : Passes slice0 profile) : Prop :=
  let lexer := {(registry passes).lexer with
    trust := fun _ _ => ∀ model : Model, model = model}
  let pipeline := Pipeline.next lexer .done
  pipeline.Trusted

private def plantedRelation (profile : Profile) (passes : Passes slice0 profile) : Prop :=
  let lexer := {(registry passes).lexer with
    success := fun source stream =>
      ∀ meaning : Source → TokenStream → Prop, meaning source stream}
  ∀ source stream, (Pipeline.next lexer .done).Corresponds source stream

private def plantedCodec (profile : Profile) (passes : Passes slice0 profile) : Prop :=
  let lexer := {(registry passes).lexer with
    trust := fun _ _ => ∀ decode : ByteArray → Option UInt8, decode ByteArray.empty = none}
  (Pipeline.next lexer .done).Trusted

private structure WrappedModel where
  decode : ByteArray → Option UInt8

private def plantedWrapped : Prop := ∀ wrapped : WrappedModel, wrapped = wrapped

private def plantedDataBinder : Prop :=
  Nonempty ((decode : ByteArray → Option UInt8) → PLift (decode ByteArray.empty = none))

private def plantedCodecIdentity : Prop :=
  Nonempty (id ((decode : ByteArray → Option UInt8) → PLift (decode ByteArray.empty = none)))

private def plantedCodecPair : Prop :=
  Nonempty (Prod.fst (((decode : ByteArray → Option UInt8) → PLift (decode ByteArray.empty = none)), Nat))

private def plantedCodecOption : Prop :=
  Nonempty ((some ((decode : ByteArray → Option UInt8) → PLift (decode ByteArray.empty = none))).getD PUnit)

private def plantedCodecList : Prop :=
  Nonempty ([((decode : ByteArray → Option UInt8) → PLift (decode ByteArray.empty = none))].headD PUnit)

private def plantedModelPair : Prop :=
  Nonempty (Prod.fst (((model : Model) → PLift (model = model)), Nat))

private def plantedModelOption : Prop :=
  Nonempty ((some ((model : Model) → PLift (model = model))).getD PUnit)

private def plantedModelList : Prop :=
  Nonempty ([((model : Model) → PLift (model = model))].headD PUnit)

private inductive PlantedInductive : Prop where
  | intro (evidence : ∀ decode : ByteArray → Option UInt8, decode ByteArray.empty = none)

private inductive PlantedConstructor : Prop where
  | intro (decode : ByteArray → Option UInt8)

private structure PlantedPassBundle where
  run : Source → Except LexRefusal WrappedModel

-- Indexed type-family controls (ISS-0114).
private inductive PlantedIndexedDecoder : Nat → Type where
  | intro (decode : ByteArray → Option UInt8) : PlantedIndexedDecoder 0

private def plantedIndexedDecoder : Prop :=
  ∀ carrier : PlantedIndexedDecoder 0, carrier = carrier

private abbrev PlantedIndexedAlias (n : Nat) := PlantedIndexedDecoder n

private def plantedIndexedAlias : Prop :=
  ∀ carrier : PlantedIndexedAlias 0, carrier = carrier

private inductive PlantedModelIndex : (ByteArray → Option UInt8) → Type where
  | unit : PlantedModelIndex (fun _ => none)

private def plantedModelIndex : Prop :=
  ∀ carrier : PlantedModelIndex (fun _ => none), carrier = carrier

private inductive PlantedCoreIndex : CoreLanguage → Type where
  | unit : PlantedCoreIndex (sliceLanguage slice0)

private def plantedCoreIndex : Prop :=
  ∀ carrier : PlantedCoreIndex (sliceLanguage slice0), carrier = carrier

private inductive DataIndexedFamily.{u} (α : Type u) : Nat → Type u where
  | zero : DataIndexedFamily α 0
  | cons {n : Nat} (head : α) (tail : DataIndexedFamily α n) : DataIndexedFamily α (n + 1)

private def plantedPolyIndexedModel : Prop :=
  ∀ carrier : DataIndexedFamily CoreLanguage 1, carrier = carrier

private def plantedPolyIndexedNested : Prop :=
  ∀ carrier : DataIndexedFamily (DataIndexedFamily (ByteArray → Option UInt8) 0) 1,
    carrier = carrier

private def plantedPolyIndexedAlias : Prop :=
  ∀ carrier : DataIndexedFamily Model 0, carrier = carrier

private def plantedMatchIndexed : Bool → Type
  | true => Nat
  | false => ByteArray → Option UInt8

private def plantedMatchIndexedProp (flag : Bool) : Prop :=
  ∀ carrier : plantedMatchIndexed flag, carrier = carrier

private structure PlantedIndexedPassBundle where
  run : Source → Except LexRefusal (Option (PlantedIndexedDecoder 0))

private structure PlantedPolyIndexedPassBundle where
  run : Source → Except LexRefusal (List (DataIndexedFamily WrappedModel 1))

private structure PlantedModelIndexPassBundle where
  run : Source → Except LexRefusal (PlantedModelIndex (fun _ => none))

private structure PlantedNestedFnPassBundle where
  run : Source → Except LexRefusal (Option (Source → TokenStream))

private abbrev PassResultAlias (α : Type) := Source → Except LexRefusal α

private structure PlantedAliasPassBundle where
  run : PassResultAlias (PlantedIndexedDecoder 0)

private def passingDataIndexed : Prop :=
  ∀ carrier : DataIndexedFamily Nat 2, carrier = carrier

private def passingRegisteredIndexed (ty : (sliceLanguage slice0).operands.Ty)
    (tys : List (sliceLanguage slice0).operands.Ty) : Prop :=
  ∀ (r : Read (sliceLanguage slice0).operands.Ty (sliceLoweringLanguage slice0).literal ty)
    (args : Args (Read (sliceLanguage slice0).operands.Ty (sliceLoweringLanguage slice0).literal) tys),
    r = r ∧ args = args

private structure PassingDataIndexedPassBundle where
  run : Source → Except LexRefusal (DataIndexedFamily UInt8 3)

private structure PassingAliasPassBundle where
  run : PassResultAlias (DataIndexedFamily UInt8 3)

-- Round-2 allow-list attack controls (Codex findings 1-3).
private inductive PlantedSubtypeDecoder : Nat → Type where
  | intro (decode : { f : ByteArray → Option UInt8 // f ByteArray.empty = none }) :
      PlantedSubtypeDecoder 0

private def plantedSubtypeDecoder : Prop :=
  ∀ carrier : PlantedSubtypeDecoder 0, carrier = carrier

private structure PlantedSubtypePassBundle where
  run : Source → Except LexRefusal (PlantedSubtypeDecoder 0)

private structure HiddenDecoderCarrier where
  carrier : Type

private def hiddenDecoderCarrier : HiddenDecoderCarrier :=
  ⟨ByteArray → Option UInt8⟩

private inductive PlantedProjDecoder : Nat → Type where
  | intro (decode : hiddenDecoderCarrier.carrier) : PlantedProjDecoder 0

private def plantedProjDecoder : Prop :=
  ∀ carrier : PlantedProjDecoder 0, carrier = carrier

private structure PlantedProjPassBundle where
  run : Source → Except LexRefusal (PlantedProjDecoder 0)

private abbrev NestedDataAlias (α : Type) := DataIndexedFamily α 1

private def plantedNestedAlias : Prop :=
  ∀ carrier : NestedDataAlias (NestedDataAlias (ByteArray → Option UInt8)), carrier = carrier

private structure PlantedNestedAliasPassBundle where
  run : Source → Except LexRefusal (NestedDataAlias (NestedDataAlias (ByteArray → Option UInt8)))

private inductive PlantedWordDecoder : Nat → Type where
  | intro (decode : ByteArray → UInt64) : PlantedWordDecoder 0

private def plantedWordDecoder : Prop :=
  ∀ carrier : PlantedWordDecoder 0, carrier = carrier

private structure PlantedWordDecoderPassBundle where
  run : Source → Except LexRefusal (PlantedWordDecoder 0)

private opaque PlantedOpaqueType : Type := Nat

private def plantedOpaque : Prop :=
  ∀ carrier : PlantedOpaqueType, carrier = carrier

private structure PlantedOpaquePassBundle where
  run : Source → Except LexRefusal PlantedOpaqueType

private structure PlantedSortField where
  carrier : Type

private def plantedSortField : Prop :=
  ∀ carrier : PlantedSortField, carrier = carrier

private structure PlantedPropField where
  predicate : Prop

private def plantedPropField : Prop :=
  ∀ carrier : PlantedPropField, carrier = carrier

private def plantedBadPredicateSubtype : Prop :=
  ∀ carrier : { _n : Nat // ¬ ∃ f : ByteArray → Option UInt8, f ByteArray.empty = none },
    carrier = carrier

private def passingMatchIndexedTrue : Prop :=
  ∀ carrier : plantedMatchIndexed true, carrier = carrier

private abbrev PassResultAliasOuter (α : Type) := PassResultAlias α

private structure PassingDoubleAliasPassBundle where
  run : PassResultAliasOuter (DataIndexedFamily UInt8 3)

private def passingDataSubtype : Prop :=
  ∀ x : { n : Nat // n < 10 }, x = x

-- ISS-0131 controls: let-bound decoder existence and its negated hypothesis in `P_print`.
private def plantedPPrintLetExists (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  let witness := ∃ decode : ByteArray → Option UInt8, decode ByteArray.empty = none
  ¬ witness → P_print (language := sliceLanguage slice0) bir output

private def plantedLetExistsPipeline (target : Concrete.Backend.LCB.Target) (slots bytes maxWork : Nat)
    (passes : Passes slice0 ⟨.llvm, target, slots, bytes, maxWork⟩) : Prop :=
  let emit := {(registry passes).emit with
    trust := plantedPPrintLetExists ⟨.llvm, target, slots, bytes, maxWork⟩}
  (Pipeline.next emit .done).Trusted

private def plantedFunctionConstExists : Prop :=
  ¬ (Function.const Nat Exists 0) (fun (decode : ByteArray → Option UInt8) => decode ByteArray.empty = none)

private def passingUnmodifiedPPrint (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  P_print (language := sliceLanguage slice0) bir output

/-! ### Codex round-2 counterexample controls (ISS-0114 / ISS-0131, all 6 counterexamples) -/

-- Counterexample (1): selecting between two partially applied Bool recursors applied to two
-- copies of `ByteArray → UInt64` and `true` hides an executable decoder field.
private def selectBoolRec (b : Bool) : Type → Type → Bool → Type :=
  Bool.casesOn (motive := fun _ => Type → Type → Bool → Type)
    b (@Bool.rec (fun _ => Type)) (@Bool.rec (fun _ => Type))

private structure PlantedRecursorDecoder (b : Bool) where
  hidden : selectBoolRec b (ByteArray → UInt64) (ByteArray → UInt64) true

private def plantedRecursorProp (b : Bool) : Prop :=
  ∀ carrier : PlantedRecursorDecoder b, carrier = carrier

private def plantedRecursorOptionProp (b : Bool) : Prop :=
  ∀ carrier : Option (PlantedRecursorDecoder b), carrier = carrier

private structure PlantedRecursorPassBundle where
  run : Bool → Except LexRefusal (PlantedRecursorDecoder true)

private structure PlantedRecursorStuckPassBundle where
  run : (b : Bool) → Except LexRefusal (Option (PlantedRecursorDecoder b))

-- Counterexample (2): dependent-index family whose second index is `Nat` at `true` and
-- `ByteArray → UInt64` at `false` must fail at `false` even AFTER visiting `true`,
-- including through a recursive constructor field (with NO outer decoder binder).
private def depIdxTy : Bool → Type
  | true => Nat
  | false => ByteArray → UInt64

private inductive PlantedDepIdx : (b : Bool) → depIdxTy b → Type where
  | empty : PlantedDepIdx true (0 : Nat)

private def plantedDepIdxFalseOnly : Prop :=
  ∀ carrier : PlantedDepIdx false (fun _ => (0 : UInt64)), carrier = carrier

private def plantedDepIdxAfterTrue : Prop :=
  ∀ (_ok : PlantedDepIdx true (0 : Nat))
    (carrier : PlantedDepIdx false (fun _ => (0 : UInt64))), carrier = carrier

set_option genSizeOf false in
private inductive PlantedDepIdxRec : (b : Bool) → depIdxTy b → Type where
  | base : PlantedDepIdxRec true (0 : Nat)
  | step (inner : PlantedDepIdxRec false (fun _ => (0 : UInt64))) : PlantedDepIdxRec true (0 : Nat)

private def plantedDepIdxRecProp : Prop :=
  ∀ carrier : PlantedDepIdxRec true (0 : Nat), carrier = carrier

private def passingDepIdxTrueOnly : Prop :=
  ∀ carrier : PlantedDepIdx true (0 : Nat), carrier = carrier

-- Counterexample (3): named `Fin` width returning 0 iff some byte decoder returns 0 on the bytes.
private noncomputable def badDecoderWidth (bs : ByteArray) : Nat :=
  open Classical in
  if ∃ decode : ByteArray → UInt64, decode bs = 0 then 0 else 1

private structure PlantedFinWidth (bs : ByteArray) where
  slot : Fin (badDecoderWidth bs)

private def plantedFinWidthProp (bs : ByteArray) : Prop :=
  ∀ carrier : PlantedFinWidth bs, carrier = carrier

private structure PlantedFinWidthPassBundle where
  run : ByteArray → Except LexRefusal (PlantedFinWidth ByteArray.empty)

private def goodDataWidth (bs : ByteArray) : Nat := bs.size + 1

private structure PassingFinWidth (bs : ByteArray) where
  slot : Fin (goodDataWidth bs)

private def passingFinWidthProp (bs : ByteArray) : Prop :=
  ∀ carrier : PassingFinWidth bs, carrier = carrier

-- Counterexample (4) (ISS-0131): three equivalent false printer guards using
-- `W := ∃ decode : ByteArray → UInt64, decode out.packageBytes.component = 0`.
-- 4a: `¬ (∃ _ : W, True)` (Prop-typed existential domain).
private def plantedPPrintNegExistsProp (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  let W := ∃ decode : ByteArray → UInt64, decode output.packageBytes.component = 0
  ¬ (∃ _ : W, True) → P_print (language := sliceLanguage slice0) bir output

-- 4b: Bool match on `decide W` (matcher discriminant carrying a classical decision of `W`).
private noncomputable def plantedPPrintMatchDecide (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  open Classical in
  let W := ∃ decode : ByteArray → UInt64, decode output.packageBytes.component = 0
  (match decide W with
   | true => False
   | false => True) → P_print (language := sliceLanguage slice0) bir output

-- 4c: Function-typed equality `(fun d => d bs) = (fun _ => 0)`.
private def plantedPPrintFnEq (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  ((fun d : ByteArray → UInt64 => d output.packageBytes.component) =
    (fun _ : ByteArray → UInt64 => (0 : UInt64))) →
    P_print (language := sliceLanguage slice0) bir output

-- Counterexample (5): locally declared predicate under `namespace LeanCompilerBackend`
-- and a custom `LT` instance implementing the false printer guard.
end EndToEndAudit

namespace LeanCompilerBackend
private def PlantedLocalGuard (bs : ByteArray) : Prop :=
  ¬ ∃ decode : ByteArray → UInt64, decode bs = 0
end LeanCompilerBackend

namespace EndToEndAudit
open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Lean Meta Elab Command

private def plantedPPrintLocalLCBNamespace (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  LeanCompilerBackend.PlantedLocalGuard output.packageBytes.component →
    P_print (language := sliceLanguage slice0) bir output

@[instance_reducible] private def evilLTInstance (bs : ByteArray) : LT Unit :=
  ⟨fun _ _ => ¬ ∃ decode : ByteArray → UInt64, decode bs = 0⟩

private def plantedPPrintCustomLT (profile : Profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  @LT.lt Unit (evilLTInstance output.packageBytes.component) () () →
    P_print (language := sliceLanguage slice0) bir output

-- Counterexample (6): inductive validation predicate with a decoder added to its `.last` constructor.
private inductive PlantedValidated : {A B : Type} → Pipeline A B → Prop where
  | done {A : Type} : PlantedValidated (.done : Pipeline A A)
  | last {A R B : Type} {edge : Stage A R B} (decode : ByteArray → UInt64) :
      edge.Validated → PlantedValidated (.next edge .done)
  | next {A R B S C D : Type} {edge : Stage A R B} {after : Stage B S C}
      {rest : Pipeline C D} : edge.Validated → edge.Compatible after →
      PlantedValidated (.next after rest) → PlantedValidated (.next edge (.next after rest))

private def plantedValidatedLastDecoder {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (route : Route) : Prop :=
  PlantedValidated (Registry.pipeline passes route).pipeline

-- Exact boundary theorems exercised against the frozen `RoutePipeline` API.
example {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    {input : Source} {output : BackendOutput profile}
    (validated : (Registry.pipeline passes route).Validated)
    (trusted : (Registry.pipeline passes route).Trusted)
    (ready : (Registry.pipeline passes route).Ready input)
    (ran : (Registry.pipeline passes route).run input = .ok output) :
    (Registry.pipeline passes route).Corresponds input output :=
  @Pipeline.endToEnd profile slice passes route input output validated trusted ready ran

example {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (hLCB : profile.backend = .lcb)
    {input : Source} {output : BackendOutput profile}
    (validated : (Registry.pipeline passes route).Validated)
    (ready : (Registry.pipeline passes route).Ready input)
    (ran : (Registry.pipeline passes route).run input = .ok output) :
    (Registry.pipeline passes route).Corresponds input output :=
  @registeredLCBEndToEnd slice profile passes route hLCB input output validated ready ran

run_cmd liftTermElabM do
  let env ← getEnv
  -- 1. Frozen `PassFunctions` schema: exact 10 fields including single `emit` and `passesAt`.
  let fields := #[`lex, `elaborate, `checkCore, `lowerCore, `lowerUnchecked, `lowerMemory,
    `buildSSA, `buildBIR, `emit, `passesAt]
  unless (getStructureInfo? env ``PassFunctions).map (·.fieldNames) == some fields do
    throwError "The pass argument must contain only the registered executable functions"
  -- 2. `RoutePipeline` and `Registry` must keep private constructors.
  for privStruct in [``RoutePipeline, ``Registry] do
    let some (.inductInfo sinfo) := env.find? privStruct
      | throwError "Missing frozen structure {privStruct}"
    unless sinfo.ctors.length == 1 && isPrivateName sinfo.ctors[0]! do
      throwError "Frozen structure {privStruct} must have a single private constructor"
  -- 3. Import-closure hygiene on the 22 frozen files:
  -- zero transitive imports of provisional `Concrete.BIR` (or other provisional compiler passes),
  -- and zero `ConcreteSpec.Spec.*` imports of `ConcreteSpec.Proofs.*`.
  let forbiddenProvisional : List Name := [
    `Concrete.BIR, `Concrete.BIR.Progress, `Concrete.SSA, `Concrete.MIR,
    `Concrete.Elab, `Concrete.Core, `Concrete.LL1,
    `Concrete.Backend.ProvisionalRuntime, `Concrete.Backend.ProvisionalObservation,
    `Concrete.Backend.LLVM, `Concrete.Backend.LCB
  ]
  for modName in env.header.moduleNames do
    if forbiddenProvisional.contains modName then
      throwError "Frozen interface closure transitively imports provisional module {modName}"
  for i in [:env.header.moduleNames.size] do
    let modName := env.header.moduleNames[i]!
    if (`ConcreteSpec.Spec).isPrefixOf modName then
      if let some mdata := env.header.moduleData[i]? then
        for imp in mdata.imports do
          if (`ConcreteSpec.Proofs).isPrefixOf imp.module then
            throwError "Specification module {modName} imports proof module {imp.module}"
  -- 4. Semantic-parameter audit of registered passes, end-to-end theorems, `Stage.Sound`,
  -- and every planted + passing control (including all 6 Codex round-2 counterexamples).
  let (_, _) ← (do
    if let some (field, reason) ← badRegisteredPasses then
      throwError "The registered pass field {field} contains an open semantic model: {reason}"
    for name in [``Pipeline.endToEnd, ``Pipeline.endToEnd_certified, ``registeredLCBEndToEnd] do
      if let some (origin, binder) ← checkDecl name then
        throwError "End-to-end statement has an open semantic binder {binder} in {origin}"
    if let some (origin, binder) ← checkDecl ``Stage.Sound then
      throwError "Stage soundness has an open semantic binder {binder} in {origin}"
    if let some (origin, binder) ← checkDecl ``PassPost then
      throwError "PassPost has an open semantic binder {binder} in {origin}"
    -- Existing wrapper controls.
    for (name, binder) in [(``plantedDataBinder, `decode),
        (``plantedCodecIdentity, `decode),
        (``plantedCodecPair, `decode),
        (``plantedCodecOption, `decode),
        (``plantedCodecList, `decode),
        (``plantedModelPair, `model),
        (``plantedModelOption, `model),
        (``plantedModelList, `model)] do
      unless (← checkDecl name) == some (privateToUserName name, binder) do
        throwError "End-to-end audit accepted a caller-selected binder in {name}"
    unless (← checkDecl ``plantedStatement) == some (`EndToEndAudit.plantedStatement, `model) do
      throwError "End-to-end audit accepted a planted semantic model parameter"
    unless (← checkDecl ``plantedRelation) == some (`EndToEndAudit.plantedRelation, `meaning) do
      throwError "End-to-end audit accepted a planted relation parameter"
    unless (← checkDecl ``plantedCodec) == some (`EndToEndAudit.plantedCodec, `decode) do
      throwError "End-to-end audit accepted a planted codec parameter"
    unless (← checkDecl ``plantedWrapped) == some (`EndToEndAudit.plantedWrapped, `wrapped) do
      throwError "End-to-end audit accepted a planted wrapped decoder"
    unless (← checkDecl ``PlantedInductive) == some (`EndToEndAudit.PlantedInductive, `decode) do
      throwError "End-to-end audit accepted a planted decoder under an inductive constructor"
    unless (← checkDecl ``PlantedConstructor) == some (`EndToEndAudit.PlantedConstructor, `decode) do
      throwError "End-to-end audit accepted a planted decoder as an inductive constructor field"
    unless (← badPassField ``PlantedPassBundle) == some `run do
      throwError "End-to-end audit accepted a planted decoder in the executable pass bundle"
    -- Indexed type-family and allow-list attack controls (ISS-0114).
    for (name, binder) in [(``plantedIndexedDecoder, `carrier),
        (``plantedIndexedAlias, `carrier),
        (``plantedModelIndex, `carrier),
        (``plantedCoreIndex, `carrier),
        (``plantedPolyIndexedModel, `carrier),
        (``plantedPolyIndexedNested, `carrier),
        (``plantedPolyIndexedAlias, `carrier),
        (``plantedMatchIndexedProp, `carrier),
        (``plantedSubtypeDecoder, `carrier),
        (``plantedProjDecoder, `carrier),
        (``plantedNestedAlias, `carrier),
        (``plantedWordDecoder, `carrier),
        (``plantedOpaque, `carrier),
        (``plantedSortField, `carrier),
        (``plantedPropField, `carrier),
        (``plantedBadPredicateSubtype, `carrier)] do
      unless (← checkDecl name) == some (privateToUserName name, binder) do
        throwError "End-to-end audit accepted a planted non-data carrier in {name}"
    for bundle in [``PlantedIndexedPassBundle, ``PlantedPolyIndexedPassBundle,
        ``PlantedModelIndexPassBundle, ``PlantedNestedFnPassBundle, ``PlantedAliasPassBundle,
        ``PlantedSubtypePassBundle, ``PlantedProjPassBundle, ``PlantedNestedAliasPassBundle,
        ``PlantedWordDecoderPassBundle, ``PlantedOpaquePassBundle] do
      unless (← badPassField bundle) == some `run do
        throwError "End-to-end audit accepted a planted non-data carrier in executable pass bundle {bundle}"
    -- ISS-0131 let-bound and Function.const controls.
    unless (← checkDecl ``plantedPPrintLetExists) == some (`EndToEndAudit.plantedPPrintLetExists, `decode) do
      throwError "End-to-end audit accepted a let-bound negated existential in plantedPPrintLetExists"
    unless (← checkDecl ``plantedLetExistsPipeline) == some (`EndToEndAudit.plantedPPrintLetExists, `decode) do
      throwError "End-to-end audit accepted a let-bound negated existential through Pipeline.Trusted"
    unless (← checkDecl ``plantedFunctionConstExists) == some (`EndToEndAudit.plantedFunctionConstExists, `decode) do
      throwError "End-to-end audit accepted Exists wrapped behind Function.const"
    -- Counterexample (1): partially applied Bool recursor hiding a decoder (bare, Option, pass bundles).
    unless (← checkDecl ``plantedRecursorProp) == some (`EndToEndAudit.plantedRecursorProp, `carrier) do
      throwError "Counterexample 1: audit accepted partially-applied recursor decoder carrier"
    unless (← checkDecl ``plantedRecursorOptionProp) == some (`EndToEndAudit.plantedRecursorOptionProp, `carrier) do
      throwError "Counterexample 1: audit accepted Option-wrapped recursor decoder carrier"
    for bundle in [``PlantedRecursorPassBundle, ``PlantedRecursorStuckPassBundle] do
      unless (← badPassField bundle) == some `run do
        throwError "Counterexample 1: audit accepted recursor decoder in pass bundle {bundle}"
    -- Counterexample (2): dependent-index memoization visit-order independence.
    if let some (origin, binder) ← checkDecl ``passingDepIdxTrueOnly then
      throwError "Counterexample 2: audit rejected passing true-indexed family ({binder} in {origin})"
    -- Even with `PlantedDepIdx true 0` ALREADY cached in `AuditState`, `false` MUST still fail!
    unless (← checkDecl ``plantedDepIdxFalseOnly) == some (`EndToEndAudit.plantedDepIdxFalseOnly, `carrier) do
      throwError "Counterexample 2: audit accepted false-indexed family after caching true index"
    unless (← checkDecl ``plantedDepIdxAfterTrue) == some (`EndToEndAudit.plantedDepIdxAfterTrue, `carrier) do
      throwError "Counterexample 2: audit accepted false-indexed family following true in same binder list"
    unless (← checkDecl ``plantedDepIdxRecProp) == some (`EndToEndAudit.plantedDepIdxRecProp, `carrier) do
      throwError "Counterexample 2: audit accepted recursive constructor referencing bad dependent index"
    -- Counterexample (3): named Fin width hiding a classical decoder premise.
    unless (← checkDecl ``plantedFinWidthProp) == some (`EndToEndAudit.plantedFinWidthProp, `carrier) do
      throwError "Counterexample 3: audit accepted Fin with named decoder-dependent width"
    unless (← badPassField ``PlantedFinWidthPassBundle) == some `run do
      throwError "Counterexample 3: audit accepted Fin with named decoder-dependent width in pass bundle"
    if let some (origin, binder) ← checkDecl ``passingFinWidthProp then
      throwError "Counterexample 3: audit rejected genuine data-only named Fin width ({binder} in {origin})"
    -- Counterexample (4) (ISS-0131): three equivalent false printer guards.
    unless (← checkDecl ``plantedPPrintNegExistsProp) == some (`EndToEndAudit.plantedPPrintNegExistsProp, `decode) do
      throwError "Counterexample 4a: audit accepted ¬ (∃ _ : W, True) printer guard"
    unless (← checkDecl ``plantedPPrintMatchDecide) == some (`EndToEndAudit.plantedPPrintMatchDecide, `decode) do
      throwError "Counterexample 4b: audit accepted match (decide W) printer guard"
    unless (← checkDecl ``plantedPPrintFnEq) == some (`EndToEndAudit.plantedPPrintFnEq, `eqType) do
      throwError "Counterexample 4c: audit accepted function-typed decoder equality printer guard"
    -- Counterexample (5): local predicate in `LeanCompilerBackend` namespace & custom `LT` instance.
    unless (← checkDecl ``plantedPPrintLocalLCBNamespace) == some (`LeanCompilerBackend.PlantedLocalGuard, `decode) do
      throwError "Counterexample 5a: audit trusted locally declared LeanCompilerBackend.* predicate"
    unless (← checkDecl ``plantedPPrintCustomLT) == some (`EndToEndAudit.plantedPPrintCustomLT, `decode) do
      throwError "Counterexample 5b: audit accepted custom LT instance hiding decoder guard"
    -- Counterexample (6): added decoder argument on `.last` constructor of validation inductive.
    unless (← checkDecl ``plantedValidatedLastDecoder) == some (`EndToEndAudit.PlantedValidated, `decode) do
      throwError "Counterexample 6: audit missed decoder argument added to validation `.last` constructor"
    -- Genuine passing controls.
    for passing in [``passingDataIndexed, ``passingRegisteredIndexed,
        ``passingMatchIndexedTrue, ``passingDataSubtype, ``passingUnmodifiedPPrint] do
      if let some (origin, binder) ← checkDecl passing then
        throwError "End-to-end audit rejected genuine data-only control {passing} ({binder} in {origin})"
    for bundle in [``PassingDataIndexedPassBundle, ``PassingAliasPassBundle,
        ``PassingDoubleAliasPassBundle] do
      if let some field ← badPassField bundle then
        throwError "End-to-end audit rejected genuine data-only pass bundle {bundle} at field {field}"
  ).run {}

end EndToEndAudit
