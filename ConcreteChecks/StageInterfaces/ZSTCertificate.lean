import Concrete.Driver.Slice1

/-! Controls for the zero-sized representation certificate (brief-v2 step 7).

Every SSA carrier here is the registered compiler's output for a Slice 1 program written as
bytes through the registered Slice 1 bundle (`Driver.Slice1.passes`): the certified lexer, the
registered `sliceParser sliceOne` (evaluated through its proved sparse equivalent), the
registered elaborator and admission, the route's lowering, `Memory.Validate.lowerMemory` and
`Memory.ReferenceSSA.buildSSAWithWork`, which hands on the carrier with the SSA work its
renaming check left. Every certificate is the one candidate discovery
(`Concrete.SSA.ZSTErasure.candidates`) proposes for the carrier it is checked against, run from
that work as the registered pass runs it. A
planted carrier is one edit of a generated carrier; the proposal for it is the producer's own,
so a refusal is the checker's verdict on that edit. Certificate plants edit a generated
certificate and are checked against the unedited carrier. -/

namespace ConcreteChecks.StageInterfaces.ZSTCertificate

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private abbrev language := sliceLanguage sliceOne
private abbrev L := sliceLoweringLanguage sliceOne
private abbrev profile : Profile :=
  Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork Driver.productionImageStackBytes

/-- The single-file Slice 1 source of `bytes`. -/
def mkSource (bytes : ByteArray) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList), ⟨0⟩, sliceOne⟩

def ssaWith (parse : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (route : Route) (bytes : ByteArray) (p : Profile := profile) : Option (SSA L p × Nat) :=
  let r := registry (Driver.Slice1.passes p)
  match r.lexer.run (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (parse stream.parserView).2 with
    | some (.ok ast) =>
      match r.elaborator.run ast with
      | .error _ => none
      | .ok pending =>
        let mir := match route with
          | .checked => (r.admission.run pending).toOption.bind fun admitted =>
              (r.lowerCore.run admitted).toOption
          | .unchecked => (r.eligibility.run pending).toOption.bind fun prepared =>
              (r.typing.run prepared).toOption.bind fun core => (r.lowerUnchecked.run core).toOption
        mir.bind fun mir => (r.lowerMemory.run mir).toOption.bind fun memory =>
          (r.buildSSA.run memory).toOption
    | _ => none

/-- The SSA carrier the registered route at profile `p` builds for `bytes`, with the SSA work left
beside it. -/
def ssaOf (route : Route) (bytes : ByteArray) (p : Profile := profile) : Option (SSA L p × Nat) :=
  ssaWith (sliceParser sliceOne).run route bytes p

theorem ssaOf_eq_sparse (route : Route) (bytes : ByteArray) (p : Profile := profile) :
    ssaOf route bytes p = ssaWith Parse.KernelEval.runEarlySparse route bytes p := by
  have hrun : (sliceParser sliceOne).run = Parse.KernelEval.runEarlySparse :=
    funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)
  unfold ssaOf
  rw [hrun]

/-- A carrier of the registered route at profile `p` is `buildSSA`'s output for some Memory
carrier. -/
theorem ssaOf_built {route : Route} {bytes : ByteArray} {p : Profile} {built : SSA L p × Nat}
    (found : ssaOf route bytes p = some built) :
    ∃ memory, (registry (Driver.Slice1.passes p)).buildSSA.run memory = .ok built := by
  unfold ssaOf ssaWith at found
  dsimp only at found
  split at found
  · cases found
  · split at found
    · split at found
      · cases found
      · obtain ⟨_, _, found⟩ := Option.bind_eq_some_iff.mp found
        obtain ⟨memory, _, found⟩ := Option.bind_eq_some_iff.mp found
        refine ⟨memory, ?_⟩
        revert found
        cases (registry (Driver.Slice1.passes p)).buildSSA.run memory <;> simp [Except.toOption]
    · cases found

/-- What the checker says about the producer's proposal for a carrier, run from the work left
beside it: the number of proposed components and the certificate verdict. -/
def verdict (built : SSA L profile × Nat) : Nat × Bool :=
  let proposal := (Concrete.SSA.ZSTErasure.candidates language built.1 built.2).1
  (proposal.length, checkZST language built.1 proposal)

/-! ### Programs -/

def moveChain : ByteArray :=
  "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let u: S = move t;\n  let S {} = move u;\n  return 20 + 22;\n}\n".toUTF8

def consume : ByteArray :=
  "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let S {} = move t;\n  return 2;\n}\n".toUTF8

def twoStructs : ByteArray :=
  "struct S {}\nstruct T {}\nfn main() -> u8 {\n  let t: S = S {};\n  let u: T = T {};\n  let S {} = move t;\n  let T {} = move u;\n  return 3;\n}\n".toUTF8

/-- The token is live when the addition overflows: admitted on the unchecked route only. -/
def liveAtOverflow : ByteArray :=
  "struct S {}\nfn main() -> u8 {\n  let t: S = S {};\n  let x: u8 = 255 + 1;\n  let S {} = move t;\n  return x;\n}\n".toUTF8

/-! ### Generated carriers are certified -/

theorem moveChain_certified : (ssaOf .checked moveChain).map verdict = some (1, true) := by
  rw [ssaOf_eq_sparse]; decide +kernel

theorem moveChain_unchecked_certified :
    (ssaOf .unchecked moveChain).map verdict = some (1, true) := by
  rw [ssaOf_eq_sparse]; decide +kernel

theorem consume_certified : (ssaOf .checked consume).map verdict = some (1, true) := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-- Two nominal types give two disjoint components. -/
theorem twoStructs_certified : (ssaOf .checked twoStructs).map verdict = some (2, true) := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-- A trap may occur while the token is live: the overflow branch reaches a trap terminator
with the root still initialized. -/
theorem liveAtOverflow_certified :
    (ssaOf .unchecked liveAtOverflow).map verdict = some (1, true) := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-- The checked route refuses that program before lowering, so there is no carrier. -/
theorem liveAtOverflow_checked_refused : ssaOf .checked liveAtOverflow = none := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-! ### Carrier plants -/

/-- Edit the body of block `block` of every function. -/
def editBody (block : Nat) (edit : List (SSAOp L) → List (SSAOp L)) (ssa : SSA L profile) :
    SSA L profile :=
  { ssa with functions := List.map (fun (fn, locals, graph) =>
      (fn, locals, { graph with blocks := graph.blocks.map fun b =>
        if b.id.id = block then { b with body := edit b.body } else b })) ssa.functions }

def eraseAt (index : Nat) (body : List (SSAOp L)) : List (SSAOp L) := body.eraseIdx index

def duplicateAt (index : Nat) (body : List (SSAOp L)) : List (SSAOp L) :=
  match body[index]? with
  | some op => body.insertIdx index op
  | none => body

def insertAt (index : Nat) (op : SSAOp L) (body : List (SSAOp L)) : List (SSAOp L) :=
  body.insertIdx index op

/-- Give the constructor at `index` a residual overflow check. -/
def residualAt (index : Nat) (body : List (SSAOp L)) : List (SSAOp L) :=
  body.modify index fun
    | .located origin (.op dst op args _ addresses) =>
      .located origin (.op dst op args [⟨0, .overflow, .residual⟩] addresses)
    | op => op

/-- Return register `token` at the type of root `root` instead of the program's result. -/
def escapeReturn (token : Nat) (root : PlaceId) (ssa : SSA L profile) : SSA L profile :=
  { ssa with functions := List.map (fun (fn, locals, graph) =>
      match AList.lookup locals root with
      | none => (fn, locals, graph)
      | some ty => (fn, locals, { graph with blocks := graph.blocks.map fun b =>
          match b.ending with
          | .ret _ => { b with ending := .ret (some ⟨ty, .value ⟨token⟩⟩) }
          | _ => b })) ssa.functions }

/-- Retype root `root` as a nominal of another name in the same module. -/
def retype (root : PlaceId) (ssa : SSA L profile) : SSA L profile :=
  { ssa with functions := List.map (fun (fn, locals, graph) =>
      (fn, AList.update locals root (fun
        | .nominal d => .nominal { d with name := ⟨"T"⟩ }
        | ty => ty), graph)) ssa.functions }

/-- Give root `root` a one-byte layout. -/
def widen (root : PlaceId) (ssa : SSA L profile) : SSA L profile :=
  { ssa with layouts := List.map (fun (fn, layouts) =>
      (fn, AList.update layouts root fun layout => { layout with size := 1 })) ssa.layouts }

/-- Proposal and verdict for a planted carrier. -/
def plantedVerdict (route : Route) (bytes : ByteArray) (plant : SSA L profile → SSA L profile) :
    Option (Nat × Bool) :=
  (ssaOf route bytes).map fun (ssa, remaining) => verdict (plant ssa, remaining)

/- `move-chain`, block 0 (the entry block 1 jumps to it):
`0 begin %0; 1 %0 := constructEmpty; 2 begin %1; 3 v0 := load move %0; 4 %1 := v0;
5 destructure %1; 6 v1 := 20 + 22`. `consume`, block 0:
`0 begin %0; 1 %0 := constructEmpty; 2 destructure %0`. -/

theorem nonzero_layout_refused :
    plantedVerdict .checked moveChain (widen ⟨0⟩) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

theorem escape_refused :
    plantedVerdict .checked moveChain (escapeReturn 0 ⟨0⟩) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

theorem wrong_nominal_refused :
    plantedVerdict .checked moveChain (retype ⟨1⟩) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

theorem residual_check_refused :
    plantedVerdict .checked moveChain (editBody 0 (residualAt 1)) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

theorem missing_begin_refused :
    plantedVerdict .checked moveChain (editBody 0 (eraseAt 2)) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

theorem repeated_begin_refused :
    plantedVerdict .checked moveChain (editBody 0 (duplicateAt 0)) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

theorem uninitialized_destructure_refused :
    plantedVerdict .checked consume (editBody 0 (eraseAt 1)) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- The token is stored twice. -/
theorem double_move_refused :
    plantedVerdict .checked moveChain (editBody 0 (duplicateAt 4)) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- A second constructor writes the already initialized root. -/
theorem overwrite_refused :
    plantedVerdict .checked moveChain (editBody 0 (duplicateAt 1)) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- Insert, at `index` of block 0, a move load of root `source` into register `token`, at the
type of root `typed`. -/
def loadAt (index token : Nat) (source typed : PlaceId) (ssa : SSA L profile) : SSA L profile :=
  match ssa.functions with
  | (fn, locals, _) :: _ =>
    match AList.lookup locals typed with
    | some ty => editBody 0 (insertAt index (.synthetic (.entryPrologue fn)
        (.load .move (ty := ty) ⟨token⟩ ⟨source, []⟩))) ssa
    | none => ssa
  | [] => ssa

/-- The token register is defined a second time, by a move out of the initialized root `%1`. -/
theorem duplicate_token_refused :
    plantedVerdict .checked moveChain (loadAt 5 0 ⟨1⟩ ⟨0⟩) = some (1, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- The token is moved out of `%0` and never stored or consumed. With no link left, discovery
proposes `%0` with `v0` and `%1` alone; the first holds the token at the normal return. -/
theorem orphan_token_refused :
    plantedVerdict .checked moveChain (editBody 0 (eraseAt 4 ∘ eraseAt 5)) = some (2, false) := by
  unfold plantedVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-! ### Certificate plants -/

/-- The verdict on a planted certificate for a generated carrier. -/
def certificateVerdict (route : Route) (bytes : ByteArray)
    (plant : List ZSTComponent → List ZSTComponent) : Option Bool :=
  (ssaOf route bytes).map fun (ssa, remaining) =>
    checkZST language ssa (plant (Concrete.SSA.ZSTErasure.candidates language ssa remaining).1)

/-- A component missing the root its token is stored into. -/
theorem partial_component_refused :
    certificateVerdict .checked moveChain
      (List.map fun c => { c with roots := c.roots.filter (· != ⟨1⟩) }) = some false := by
  unfold certificateVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- A component missing its token register. -/
theorem missing_token_refused :
    certificateVerdict .checked moveChain (List.map fun c => { c with values := [] }) =
      some false := by
  unfold certificateVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- The same component listed twice is not disjoint from itself. -/
theorem repeated_component_refused :
    certificateVerdict .checked moveChain (fun cs => cs ++ cs) = some false := by
  unfold certificateVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- Claim every root initialized at block 0. -/
def claimInitialized (claim : BlockId × ZSTTypestate) : BlockId × ZSTTypestate :=
  if claim.1.id = 0 then
    (claim.1, { claim.2 with roots := List.map (fun r => (r.1, .initialized)) claim.2.roots })
  else claim

/-- Block 0 claimed with every root initialized, which the entry block's jump does not reach. -/
theorem wrong_claim_refused :
    certificateVerdict .checked moveChain
      (List.map fun c => { c with blockStates := List.map claimInitialized c.blockStates }) =
      some false := by
  unfold certificateVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- The unedited proposal passes, so each certificate plant above is refused for its edit. -/
theorem unedited_certificate_accepted :
    certificateVerdict .checked moveChain id = some true := by
  unfold certificateVerdict; rw [ssaOf_eq_sparse]; decide +kernel

/-- Discovery's checked output is the full proposal on a generated carrier. -/
theorem moveChain_discover :
    (ssaOf .checked moveChain).map (fun (ssa, remaining) =>
      let proposed := (Concrete.SSA.ZSTErasure.candidates language ssa remaining).1
      Concrete.SSA.ZSTErasure.discover language ssa proposed == proposed) = some true := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-! ### Accounting with the zero-sized reason -/

/-- Whether eliminating instruction `index` of block 0 is justified by the reason carrying the
(edited) first proposed component. The account is empty: the reason does not depend on it. -/
def justifies (index : Nat) (edit : ZSTComponent → ZSTComponent := id) : Option Bool :=
  (ssaOf .checked moveChain).map fun (ssa, remaining) =>
    match (Concrete.SSA.ZSTErasure.candidates language ssa remaining).1 with
    | component :: _ =>
      checkEliminationJustified (language := language) (point := .ssa) ssa ⟨[], [], by decide,
        by decide, by decide, by decide⟩ ⟨ssa.entry, ⟨0⟩, .instruction index⟩
        (.zeroSizedRepresentation (edit component))
    | [] => false

/-- The lifetime start, constructor, store and destructure are component actions. -/
theorem component_actions_justified :
    justifies 0 = some true ∧ justifies 1 = some true ∧ justifies 4 = some true ∧
      justifies 5 = some true := by
  unfold justifies; rw [ssaOf_eq_sparse]; decide +kernel

/-- The addition is not a component action, and the synthetic load at index 3 is not an
occurrence. -/
theorem non_actions_refused : justifies 6 = some false ∧ justifies 3 = some false := by
  unfold justifies; rw [ssaOf_eq_sparse]; decide +kernel

/-- The reason's descriptor is validated: a partial component justifies nothing. -/
theorem partial_descriptor_refused :
    justifies 0 (fun c => { c with roots := c.roots.filter (· != ⟨1⟩) }) = some false := by
  unfold justifies; rw [ssaOf_eq_sparse]; decide +kernel

/-- The zero-sized reason is justified only at SSA. -/
theorem zeroSized_ssa_only {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {point : IRPoint} (ir : AtLang lang profile point) (account : Account)
    (occ : Occurrence) (component : ZSTComponent)
    (justified : EliminationJustified ir account occ (.zeroSizedRepresentation component)) :
    point = .ssa := by
  cases justified with
  | zeroSizedRepresentation eliminates =>
    cases point with
    | ssa => rfl
    | mir | memory | bir => exact eliminates.elim

end ConcreteChecks.StageInterfaces.ZSTCertificate
