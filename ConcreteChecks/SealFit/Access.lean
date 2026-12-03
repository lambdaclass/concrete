import Concrete.Validation.RegisterFormation
import Concrete.Memory.StepChoice

namespace ConcreteChecks.SealFit

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
variable {memory : Memory lang profile} {ssa : SSA lang profile}

-- RegisterFormation.lean already ports the three fields of the spike's Formed.
theorem formed (h : ssa.RegisterFormation (language := language)) : ssa.Formed := h.formed

theorem originsBind (h : ssa.WF (language := language)) :
    ∀ origin ∈ ssa.origins, ∃ span, origin.lexical.Binds ssa.project span :=
  h.origins_bind

theorem checkHandoff_iff :
    Concrete.SSA.checkHandoff (language := language) ssa = true ↔ ssa.WF (language := language) :=
  Concrete.SSA.checkHandoff_iff ssa

def PreservesOwnIdsBounded (core : CoreLanguage) : Prop :=
  ∀ env op inputs output values target addresses before result effects after,
    core.operation env op inputs output values target addresses before result effects after →
    Own.OwnIdsBounded before.ownership → Own.OwnIdsBounded after.ownership

structure SimStatic (memory : Memory lang profile) (ssa : SSA lang profile) : Prop where
  form : ssa.Formed
  own : PreservesOwnIdsBounded language
  db : memory.DefinitelyBound (language := language)
  vp : memory.VirtualParamsWF
  pp : memory.PromotionPlacesWF language
  layouts : memory.LayoutsWF

local notation "source" => Memory.Execution (language := language)
local notation "target" => SSA.Execution (language := language)
local notation "rv" => SSA.regView (language := language) ssa

-- The spike's execution boundary, including the trace obligation at a pair of steps.
example {q : MemoryRegisters language profile} :
    (target).initial ssa q ↔ q = (rv).entryState :=
  SSA.execution_initial_iff

example {p : MemoryRegisters language profile} :
    (source).initial memory p ↔ p = memory.entryState :=
  Memory.execution_initial_iff

example {q q' : MemoryRegisters language profile} :
    (target).step ssa q q' ↔ (rv).Step q q' :=
  SSA.execution_step_iff

example {p p' : MemoryRegisters language profile} :
    (source).step memory p p' ↔ memory.Step p p' :=
  Memory.execution_step_iff

example {q : MemoryRegisters language profile} {o : Concrete.Contracts.Observation} :
    (target).result ssa q o ↔ (rv).hostedResult q = some o :=
  SSA.execution_result_iff

example {p : MemoryRegisters language profile} {o : Concrete.Contracts.Observation} :
    (source).result memory p o ↔ memory.hostedResult p = some o :=
  Memory.execution_result_iff

theorem traceOfSteps {p p' q q' : MemoryRegisters language profile}
    (effects : q.effects = p.effects) (hm : (source).step memory p p') (hs : (target).step ssa q q') :
    (source).trace memory p = (target).trace ssa q :=
  trace_agree effects
    ((RegView.hostedResult_none_of_step (SSA.execution_step_iff.mp hs)).trans
      (Memory.hostedResult_none_of_step (Memory.execution_step_iff.mp hm)).symm)

example (base : Nat) (site : CFGSite) (dests : List (Sigma (Place language.operands.Ty)))
    (args : List (Sigma (SSARead _ lang.literal))) :
    decodeRegOp base (.synthetic site (.transfer dests args)) =
      .synthetic site (.transfer dests (args.map (BIR.operand base))) := rfl

example (base : Nat) (t : IntTy) (dst : SSADest _ (lang.intTy t)) (flag : SSADest _ lang.bool)
    (lhs rhs : SSARead _ lang.literal (lang.intTy t)) :
    decodeInst base (.addWithOverflow t dst flag lhs rhs) =
      .addWithOverflow t (decodeDest base dst) (decodeDest base flag)
        (BIR.registerRead base lhs) (BIR.registerRead base rhs) := rfl


example :
    (rv).Initial (rv).entryState ∨
      ((∀ n, ¬ (rv).Step (rv).entryState n) ∧ (rv).hostedResult (rv).entryState = none) :=
  RegView.entryState_initial_or_stuck _

example (p n : MemoryRegisters language profile) (o : Origin) (i : MemoryInst lang) (exhausting : Bool) :
    (rv).opStep p n (.located o i) exhausting ↔
      (rv).metaView.InstructionStepWith p n false true i exhausting :=
  Iff.rfl

example (p n : MemoryRegisters language profile) (site : CFGSite)
    (dests : List (Sigma (Place language.operands.Ty)))
    (args : List (Sigma (MemoryRead _ lang.literal))) (exhausting : Bool) :
    (rv).opStep p n (.synthetic site (.transfer dests args)) exhausting ↔
      ∃ values afterRead stored,
        (rv).metaView.readOperands args p = some (values, afterRead) ∧
        args.map Sigma.fst = dests.map Sigma.fst ∧
        (rv).metaView.ParamOutcome (dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)
          values afterRead stored exhausting ∧
        n = stored.advance :=
  Iff.rfl

example (p n : MemoryRegisters language profile) (site : CFGSite) (mode : ReadMode)
    {ty : language.operands.Ty} (dst src : MemoryPlace _ ty) (exhausting : Bool) :
    (rv).opStep p n (.synthetic site (.load mode dst src)) exhausting ↔
      ∃ value afterRead stored,
        (rv).metaView.readValue p (mode.toMemoryRead src) = some (value, afterRead) ∧
        (rv).metaView.ParamOutcome [⟨ty, dst⟩] [value] afterRead stored exhausting ∧
        n = stored.advance :=
  Iff.rfl


-- The metadata and body lookups used by source-point and frame relations.
def metaBlock (base : Nat) (b : SSABlock lang) : MemoryBlock lang :=
  ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
    lowerSSATerm base b.ending, b.boundaryOrigins⟩

private theorem metaFunctions :
    (rv).metaView.functions = AList.map (fun (locals, graph) =>
      (locals ++ registerDecls (graphBase locals graph) graph,
        (⟨graph.entry, graph.blocks.map (metaBlock (graphBase locals graph))⟩ : MemoryGraph lang)))
      ssa.functions := by
  simp only [SSA.regView, registerView, AList.map, List.map_map]
  apply List.map_congr_left
  rintro ⟨fn, locals, graph⟩ _
  rfl

theorem metaGraphAt (fn : FnId) :
    (rv).metaView.graphAt fn = (AList.lookup ssa.functions fn).map fun (locals, graph) =>
      ⟨graph.entry, graph.blocks.map (metaBlock (graphBase locals graph))⟩ := by
  unfold Memory.graphAt
  rw [metaFunctions, AList.lookup_map]
  cases AList.lookup ssa.functions fn <;> rfl

theorem rootTypeAt (fn : FnId) (p : PlaceId) {locals : LocalTypes language.operands.Ty}
    {graph : SSAGraph lang} (found : AList.lookup ssa.functions fn = some (locals, graph)) :
    (rv).metaView.rootType fn p = AList.lookup (locals ++ registerDecls (graphBase locals graph) graph) p := by
  unfold Memory.rootType
  rw [metaFunctions, AList.lookup_map, found]
  rfl

theorem bodyAt (fn : FnId) (b : BlockId) {locals : LocalTypes language.operands.Ty}
    {graph : SSAGraph lang} (found : AList.lookup ssa.functions fn = some (locals, graph)) :
    (rv).bodyAt fn b = AList.lookup (graph.blocks.toList.map fun block =>
      (block.id, block.body.map (decodeRegOp (graphBase locals graph)))) b := by
  have bodies : (rv).bodies = AList.map (fun (locals, graph) =>
    graph.blocks.toList.map (fun block =>
      (block.id, block.body.map (decodeRegOp (graphBase locals graph))))) ssa.functions := by
    simp only [SSA.regView, registerView, AList.map, List.map_map]
    apply List.map_congr_left
    rintro ⟨fn, locals, graph⟩ _
    rfl
  unfold RegView.bodyAt
  rw [bodies, AList.lookup_map, found]
  rfl


example {p p' : MemoryRegisters language profile} :
    (source).step memory p p' ↔
      ∃ choice : StepChoice language, memory.StepWith choice p p' :=
  Memory.execution_step_iff.trans Memory.step_iff_stepWith

example {q q' : MemoryRegisters language profile} :
    (target).step ssa q q' ↔
      ∃ choice : StepChoice language, (rv).StepWith choice q q' :=
  SSA.execution_step_iff.trans RegView.step_iff_stepWith

end ConcreteChecks.SealFit
