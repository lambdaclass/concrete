import ConcreteChecks.StageInterfaces.ZSTCertificate

/-! Controls for the zero-sized representation projection (brief-v2 step 8, first part).

Carriers come from bytes through the registered route (`ZSTCertificate.ssaOf`). The pass
`ZSTErasure.pass` proposes its own certificate; `buildBIR`, the backend feature scan and `emit`
are the registered stage functions. -/

namespace ConcreteChecks.StageInterfaces.ZSTErasureControls

open Concrete Concrete.Interfaces ConcreteSpec.StageInterface
open ConcreteChecks.StageInterfaces.ZSTCertificate

private abbrev language := sliceLanguage sliceOne
private abbrev profile : Profile :=
  Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork

private def passes : Passes sliceOne profile where
  lex := Lex.lexStream
  elaborate := IntegratedCore.elaborate sliceOne
  checkCore := ConcreteSpec.Admission.checkInput
  lowerCore := Core.LowerMIR.lowerCore
  lowerUnchecked := Core.LowerMIR.lowerUnchecked
  lowerMemory := Memory.Validate.lowerMemory
  buildSSA := Memory.ReferenceSSA.buildSSA
  buildBIR := BIR.Build.build
  emit := Backend.ValidateEmit.emit (language := language)

/-- What happens downstream of a carrier: whether `buildBIR` succeeds, whether the backend
feature scan finds nothing unsupported, and whether `emit` succeeds. -/
def downstream (ssa : SSA (sliceLoweringLanguage sliceOne) profile) : Bool × Bool × Bool :=
  match (registry passes).buildBIR.run ssa with
  | .error _ => (false, false, false)
  | .ok bir => (true, (firstUnsupported (language := language) bir).isNone,
      ((registry passes).emit.run bir).toBool)

/-- Downstream of the pass's output, if it releases one. -/
def afterPass (route : Route) (bytes : ByteArray) : Option (Option (Bool × Bool × Bool)) :=
  (ssaOf route bytes).map fun ssa =>
    (Concrete.SSA.ZSTErasure.pass language ssa).map fun (output, _) => downstream output

/-- Downstream of the unprojected carrier. -/
def withoutPass (route : Route) (bytes : ByteArray) : Option (Bool × Bool × Bool) :=
  (ssaOf route bytes).map downstream

/-- Without the projection, the zero-sized root's lifetime start reaches the backend scan. -/
theorem consume_unprojected_unsupported :
    withoutPass .checked consume = some (true, false, false) := by
  unfold withoutPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem consume_projected_emits :
    afterPass .checked consume = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem moveChain_projected_emits :
    afterPass .checked moveChain = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem moveChain_unchecked_projected_emits :
    afterPass .unchecked moveChain = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem twoStructs_projected_emits :
    afterPass .checked twoStructs = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

/-- The overflow trap with a live token is kept by the projection. -/
theorem liveAtOverflow_projected_emits :
    afterPass .unchecked liveAtOverflow = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

/-- A program without zero-sized roots: the pass declines, and the adapter keeps the input. -/
theorem addition_declined :
    afterPass .checked "fn main() -> u8 {\n  return 20 + 22;\n}\n".toUTF8 = some none := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

/-- A carrier whose token escapes through the return: discovery proposes nothing it can
certify, so the pass declines. -/
theorem escape_declined :
    (ssaOf .checked moveChain).map (fun ssa =>
      (Concrete.SSA.ZSTErasure.pass language (escapeReturn 0 ⟨0⟩ ssa)).isNone) = some true := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-- The account of `move-chain` eliminates the five located component instructions with the
zero-sized reason and maps the addition from index 6 to index 0. -/
theorem moveChain_account :
    (ssaOf .checked moveChain).map (fun ssa =>
      (Concrete.SSA.ZSTErasure.pass language ssa).map fun (_, account) =>
        (List.map (fun (entry : Occurrence × EliminationReason) => entry.1.slot) account.eliminated,
          account.mapped.filterMap fun (out, srcs) =>
            match out.slot with
            | .instruction _ => some (out.slot, srcs.map (·.slot))
            | _ => none)) =
      some (some ([.instruction 0, .instruction 1, .instruction 2, .instruction 4, .instruction 5],
        [(.instruction 0, [.instruction 6])])) := by
  rw [ssaOf_eq_sparse]; decide +kernel

end ConcreteChecks.StageInterfaces.ZSTErasureControls
