import Concrete.Validation.RegisterFormation
import Concrete.Memory.StepChoice

/-! Shared final-carrier fixtures for SSA validation, pass accounting and BIR formation. -/

namespace StageInterfaceControls.SSAFixtures

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

abbrev language := sliceLanguage slice0
abbrev lowering : LoweringLanguage EarlyTy := sliceLoweringLanguage slice0
abbrev byteTy : EarlyTy := lowering.intTy .u8

def main : FnId :=
  ⟨⟨⟨⟨"pkg"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩

def project : Project :=
  Project.singleton mainSourcePath (SourceText.ofBytes "fn main() -> u8 { return 255 + 1 + 250; }".toUTF8.data.toList)

def addOrigin : Origin := ⟨⟨0⟩, ⟨⟨0⟩, 29, 30, 1, 30⟩, ⟨.function main, ⟨[]⟩⟩⟩

def profile (backend : BackendKind := .lcb) (slots : Nat := 64) : Profile :=
  ⟨backend, .x86_64Linux, slots, 4096, 1000000⟩

def byteRead (value : UInt8) : SSARead EarlyTy lowering.literal byteTy :=
  .literal ⟨[value]⟩

def ssa (p : Profile) (graph : SSAGraph lowering) : SSA lowering p :=
  ⟨project, main, [(main, ⟨[], some byteTy⟩)], [(main, [], graph)], [], [], []⟩

def bir (p : Profile) (graph : BIRGraph lowering) (sites : TrapTable := #[]) : BIR lowering p :=
  ⟨project, main, [(main, ⟨[], some byteTy⟩)], [(main, [], graph)], [], sites, [], []⟩

def guardedAdd (left right : UInt8) (origin : Origin := addOrigin) : SSABlock lowering :=
  ⟨⟨0⟩, [],
    [.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (byteRead left) (byteRead right))],
    .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨byteTy, .value ⟨0⟩⟩]⟩, []⟩

def addContinuation : SSABlock lowering :=
  ⟨⟨2⟩, [⟨byteTy, ⟨2⟩⟩], [], .ret (some ⟨byteTy, .value ⟨2⟩⟩), []⟩

def addEntry : SSABlock lowering := ⟨⟨3⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩

def ssaAdd (p : Profile) (left right : UInt8) : SSA lowering p :=
  ssa p ⟨addEntry.id, #[guardedAdd left right, ⟨⟨1⟩, [], [], .trap .overflow addOrigin, []⟩,
    addContinuation, addEntry]⟩

def birAdd (p : Profile) (left right : UInt8) (sites : TrapTable := #[⟨.overflow, addOrigin⟩]) :
    BIR lowering p :=
  let guard := guardedAdd left right
  bir p ⟨addEntry.id, #[
    ⟨guard.id, guard.params, guard.body,
      .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨byteTy, .value ⟨0⟩⟩]⟩, []⟩,
    ⟨⟨1⟩, [], [], .trap ⟨0⟩, []⟩,
    ⟨addContinuation.id, addContinuation.params, [], .ret (some ⟨byteTy, .value ⟨2⟩⟩), []⟩,
    ⟨addEntry.id, [], [], .jump ⟨⟨0⟩, []⟩, []⟩]⟩ sites

def ssaReturning (p : Profile) (block : BlockId) (value : UInt8) : SSA lowering p :=
  ssa p ⟨block, #[⟨block, [], [], .ret (some ⟨byteTy, byteRead value⟩), []⟩]⟩

def birReturning (p : Profile) (block : BlockId) (value : UInt8) : BIR lowering p :=
  bir p ⟨block, #[⟨block, [], [], .ret (some ⟨byteTy, byteRead value⟩), []⟩]⟩

example : Concrete.SSA.checkHandoff (language := language) (ssaAdd (profile .lcb) 255 1) = true := by
  decide +kernel

private def retBody (body : List (SSAOp lowering)) : SSAGraph lowering :=
  ⟨⟨0⟩, #[⟨⟨0⟩, [], body, .ret (some ⟨byteTy, byteRead 0⟩), []⟩]⟩

private def site : CFGSite := .entryPrologue main
private def bytePlace : Place EarlyTy byteTy := ⟨⟨0⟩, []⟩
private def boolPlace : Place EarlyTy lowering.bool := ⟨⟨0⟩, []⟩

private def readOp (dst : SSADest EarlyTy byteTy) (checks : List OperationCheck := []) : SSAOp lowering :=
  .located addOrigin (.op (opcode := .read) dst () (.cons (byteRead 1) .nil) checks)

private def withByteLocal (body : List (SSAOp lowering)) : SSA lowering (profile .lcb) :=
  { ssa (profile .lcb) (retBody body) with
    functions := [(main, [(⟨0⟩, byteTy)], retBody body)]
    layouts := [(main, [(⟨0⟩, Layout.scalar 1 1)])] }

example : (ssa (profile .lcb) (retBody [
    .synthetic site (.transfer [] []), readOp (.reg ⟨0⟩),
    .synthetic site (.transfer [] []), readOp (.reg ⟨1⟩)])).occurrences =
    [(⟨main, ⟨0⟩, .instruction 1⟩, addOrigin), (⟨main, ⟨0⟩, .instruction 3⟩, addOrigin)] := rfl

example : (withByteLocal [readOp (.reg ⟨1⟩),
    .synthetic site (.transfer [⟨byteTy, bytePlace⟩] [⟨byteTy, .value ⟨1⟩⟩])]).checkRegisterFormation
    (language := language) = true := by decide +kernel

example : (withByteLocal [
    .synthetic site (.transfer [⟨byteTy, bytePlace⟩] [⟨lowering.bool, .literal ⟨[1]⟩⟩])]).checkRegisterFormation
    (language := language) = false := by decide +kernel

example : (withByteLocal [
    .synthetic site (.transfer [⟨byteTy, bytePlace⟩] [⟨byteTy, .value ⟨1⟩⟩]),
    readOp (.reg ⟨1⟩)]).checkRegisterFormation (language := language) = false := by decide +kernel

example : (ssa (profile .lcb) (retBody [readOp (.place bytePlace)])).checkRegisterFormation
    (language := language) = false := by decide +kernel

private def overlapField : FieldId := ⟨.struct ⟨main.module, ⟨"Record"⟩⟩, ⟨"flag"⟩⟩
private def overlappingFlag : Place EarlyTy lowering.bool := ⟨bytePlace.root, [overlapField]⟩
private abbrev overlapLanguage : CoreLanguage := { language with
  fieldType := fun (ty : EarlyTy) field =>
    if ty == byteTy && field == overlapField then some lowering.bool else language.fieldType ty field }

example : placeValid overlapLanguage [(bytePlace.root, byteTy)] overlappingFlag = true := by
  decide +kernel

example : (withByteLocal [.located addOrigin
    (.addWithOverflow .u8 (.place bytePlace) (.place overlappingFlag)
      (byteRead 1) (byteRead 2))]).checkRegisterFormation
    (language := overlapLanguage) = false := by decide +kernel

example : (withByteLocal [.located addOrigin
    (.addWithOverflow .u8 (.place bytePlace) (.reg ⟨0⟩)
      (byteRead 1) (byteRead 2))]).checkRegisterFormation
    (language := overlapLanguage) = true := by decide +kernel

example : (ssa (profile .lcb) (retBody [.located addOrigin
    (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨0⟩) (byteRead 1) (byteRead 2))])).checkRegisterFormation
    (language := language) = false := by decide +kernel

example : (ssa (profile .lcb) (retBody [readOp (.reg ⟨0⟩) [⟨0, .overflow, .residual⟩]])).checkRegisterFormation (language := language) = false := by decide +kernel

private def unboundOrigin : Origin := { addOrigin with lexical := { addOrigin.lexical with file := ⟨1⟩ } }

private def unbound : SSA lowering (profile .lcb) :=
  ssa (profile .lcb) (retBody [.located unboundOrigin
    (.op (opcode := .read) (ty := byteTy) (.reg ⟨0⟩) () (.cons (byteRead 1) .nil))])

example : unbound.checkRegisterFormation (language := language) = true := by decide +kernel
example : Concrete.SSA.checkHandoff (language := language) unbound = false := by decide +kernel

example : ((ssaReturning (profile .lcb) ⟨0⟩ 0).regView (language := language)).opBodyOk
    (language := language) (.located addOrigin (.call main none [])) = false := by decide +kernel

private def deadValueAccount : Account :=
  { mapped := [], eliminated := [(⟨main, ⟨0⟩, .instruction 0⟩, .deadValue)] }

example : ¬ (withByteLocal [readOp (.reg ⟨1⟩),
    .synthetic site (.transfer [⟨byteTy, bytePlace⟩] [⟨byteTy, .value ⟨1⟩⟩])]).AccountsFor
      (withByteLocal []) deadValueAccount := by
  intro h
  have eliminated := h.2.2.2 ⟨main, ⟨0⟩, .instruction 0⟩ .deadValue rfl
  cases eliminated with
  | deadValue _ users _ _ _ _ =>
    have use := users ⟨main, ⟨0⟩, .instruction 1⟩ (by decide)
    obtain ⟨reason, found⟩ := use
    cases found

private def scanSingle (op : SSAOp lowering) : Option (FeatureCause (profile .lcb)) :=
  let b : Block _ _ _ := ⟨⟨1⟩, [], [op], .ret (some ⟨byteTy, byteRead 0⟩), []⟩
  let entry : Block _ _ _ := ⟨⟨0⟩, [], [], .ret (some ⟨byteTy, byteRead 0⟩), []⟩
  firstUnsupported (language := language) (bir (profile .lcb) ⟨⟨0⟩, #[entry, b]⟩)

private def storeCause : Option (FeatureCause (profile .lcb)) :=
  some (.unsupportedStorage .store main (.instruction ⟨1⟩ 0))

example : scanSingle (readOp (.place bytePlace)) = storeCause := rfl
example : scanSingle (.located addOrigin
    (.addWithOverflow .u8 (.place bytePlace) (.reg ⟨0⟩) (byteRead 1) (byteRead 2))) = storeCause := rfl
example : scanSingle (.located addOrigin
    (.addWithOverflow .u8 (.reg ⟨0⟩) (.place boolPlace) (byteRead 1) (byteRead 2))) = storeCause := rfl
example : scanSingle (.located addOrigin
    (.destructure (.materialized bytePlace) [(⟨.struct ⟨main.module, ⟨"Record"⟩⟩, ⟨"field"⟩⟩, ⟨byteTy, .place bytePlace⟩)])) = storeCause := rfl
example : scanSingle (.located addOrigin (.call main (some ⟨byteTy, .place bytePlace⟩) [])) = storeCause := rfl
example : scanSingle (.located addOrigin (.assign bytePlace (byteRead 1))) = storeCause := rfl
example : scanSingle (.synthetic site (.transfer [] [])) = storeCause := rfl
example : scanSingle (.synthetic site (.load .copy ⟨0⟩ bytePlace)) =
    some (.unsupportedStorage .load main (.instruction ⟨1⟩ 0)) := rfl

private def memoryPlainAdd (checks : List OperationCheck) : MemoryInst lowering :=
  .op (opcode := .arithmetic (.plain .add)) (types := [byteTy, byteTy])
    ⟨bytePlace, .virtual⟩ () (.cons (.literal ⟨[1]⟩) (.cons (.literal ⟨[2]⟩) .nil)) checks

example : (memoryPlainAdd []).IsNonResidualPlainAddAt (language := language) byteTy :=
  ⟨rfl, rfl, rfl⟩

example : ¬ (memoryPlainAdd [⟨0, .divisionByZero, .residual⟩]).IsNonResidualPlainAddAt
    (language := language) byteTy :=
  fun h => Bool.noConfusion h.2.2

end StageInterfaceControls.SSAFixtures
