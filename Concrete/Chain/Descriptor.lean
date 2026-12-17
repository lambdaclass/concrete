import Concrete.Interfaces.Pipeline

/-!
# The typed descriptor of the registered chain

The registered pipeline (`Registry.pipeline`) is a sequence of registry slots: twelve stage
edges and four intra-IR pass blocks. `RegistrySlot a b` names one slot by the carrier points
it connects, so a sequence of slots (`SlotSeq`) is well typed only when adjacent slots meet at
the same carrier. `routeSlots` is the descriptor's ordered slot sequence of each route, and
`assemble_routeSlots` proves that assembling it from any registry bundle gives exactly the
sealed route construction.

The descriptor does not mention any proof. The expected contract of each slot
(`RegistrySlot.Contract`) and the chain witness are in `Concrete.Chain.Witness`.
-/

namespace Concrete.Chain

open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The carrier points of the registered chain. The checked route admits the elaborated
input (`admitted`); the unchecked route checks eligibility (`prepared`) and then static typing
(`typed`). -/
inductive Point where
  | source | tokens | parsed | pending | admitted | prepared | typed
  | mir | memory | ssa | bir | output
  deriving DecidableEq, Repr

/-- The carrier at each point, at the repository-selected slice and full profile. The SSA point
carries the SSA work left beside the program (`buildSSA`'s output, the metered SSA passes'
carrier). -/
@[reducible] def Carrier (slice : Slice) (profile : Profile) : Point → Type
  | .source => Source
  | .tokens => TokenStream
  | .parsed => Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)
  | .pending => AdmissionInput (sliceLanguage slice)
  | .admitted => Admitted (sliceLanguage slice)
  | .prepared => CoreInput (sliceLanguage slice)
  | .typed => CoreInput (sliceLanguage slice)
  | .mir => MIR (sliceLoweringLanguage slice) profile
  | .memory => Memory (sliceLoweringLanguage slice) profile
  | .ssa => SSA (sliceLoweringLanguage slice) profile × Nat
  | .bir => BIR (sliceLoweringLanguage slice) profile
  | .output => BackendOutput profile

/-- A registry slot, indexed by the carrier points it connects: the twelve stage edges of
`Edge` and the four intra-IR pass blocks. -/
inductive RegistrySlot : Point → Point → Type where
  | lexer : RegistrySlot .source .tokens
  | parser : RegistrySlot .tokens .parsed
  | elaborator : RegistrySlot .parsed .pending
  | eligibility : RegistrySlot .pending .prepared
  | typing : RegistrySlot .prepared .typed
  | admission : RegistrySlot .pending .admitted
  | lowerCore : RegistrySlot .admitted .mir
  | lowerUnchecked : RegistrySlot .typed .mir
  | mirPasses : RegistrySlot .mir .mir
  | lowerMemory : RegistrySlot .mir .memory
  | memoryPasses : RegistrySlot .memory .memory
  | buildSSA : RegistrySlot .memory .ssa
  | ssaPasses : RegistrySlot .ssa .ssa
  | buildBIR : RegistrySlot .ssa .bir
  | birPasses : RegistrySlot .bir .bir
  | emit : RegistrySlot .bir .output

/-- What a slot holds in the registry: a stage edge or the pass list at an IR point. -/
inductive SlotKind where
  | stage (edge : Edge)
  | passes (k : IRPoint)
  deriving DecidableEq, Repr

/-- The kind of each slot. -/
def RegistrySlot.kind {a b : Point} : RegistrySlot a b → SlotKind
  | .lexer => .stage .lexer
  | .parser => .stage .parser
  | .elaborator => .stage .elaborator
  | .eligibility => .stage .eligibility
  | .typing => .stage .typing
  | .admission => .stage .admission
  | .lowerCore => .stage .lowerCore
  | .lowerUnchecked => .stage .lowerUnchecked
  | .mirPasses => .passes .mir
  | .lowerMemory => .stage .lowerMemory
  | .memoryPasses => .passes .memory
  | .buildSSA => .stage .buildSSA
  | .ssaPasses => .passes .ssa
  | .buildBIR => .stage .buildBIR
  | .birPasses => .passes .bir
  | .emit => .stage .emit

/-- The `Registry` projection each slot reads. -/
def RegistrySlot.field {a b : Point} : RegistrySlot a b → Lean.Name
  | .lexer => `lexer
  | .parser => `parser
  | .elaborator => `elaborator
  | .eligibility => `eligibility
  | .typing => `typing
  | .admission => `admission
  | .lowerCore => `lowerCore
  | .lowerUnchecked => `lowerUnchecked
  | .mirPasses => `mirPasses
  | .lowerMemory => `lowerMemory
  | .memoryPasses => `memoryPasses
  | .buildSSA => `buildSSA
  | .ssaPasses => `ssaPasses
  | .buildBIR => `buildBIR
  | .birPasses => `birPasses
  | .emit => `emit

/-- A slot with its endpoints, for inventories. -/
structure AnySlot where
  source : Point
  target : Point
  slot : RegistrySlot source target

/-- Every registry slot, in registry field order. -/
def allSlots : List AnySlot :=
  [⟨_, _, .lexer⟩, ⟨_, _, .parser⟩, ⟨_, _, .elaborator⟩, ⟨_, _, .eligibility⟩,
   ⟨_, _, .typing⟩, ⟨_, _, .admission⟩, ⟨_, _, .lowerCore⟩, ⟨_, _, .lowerUnchecked⟩,
   ⟨_, _, .mirPasses⟩, ⟨_, _, .lowerMemory⟩, ⟨_, _, .memoryPasses⟩, ⟨_, _, .buildSSA⟩,
   ⟨_, _, .ssaPasses⟩, ⟨_, _, .buildBIR⟩, ⟨_, _, .birPasses⟩, ⟨_, _, .emit⟩]

/-- The pipeline a slot denotes in a registry: a stage edge alone, or the folded pass block. -/
def RegistrySlot.pipeline {slice : Slice} {profile : Profile} (r : Registry slice profile) :
    {a b : Point} → RegistrySlot a b → Pipeline (Carrier slice profile a) (Carrier slice profile b)
  | _, _, .lexer => .next r.lexer .done
  | _, _, .parser => .next r.parser .done
  | _, _, .elaborator => .next r.elaborator .done
  | _, _, .eligibility => .next r.eligibility .done
  | _, _, .typing => .next r.typing .done
  | _, _, .admission => .next r.admission.toStage .done
  | _, _, .lowerCore => .next r.lowerCore .done
  | _, _, .lowerUnchecked => .next r.lowerUnchecked .done
  | _, _, .mirPasses => r.mirPasses
  | _, _, .lowerMemory => .next r.lowerMemory .done
  | _, _, .memoryPasses => r.memoryPasses
  | _, _, .buildSSA => .next r.buildSSA .done
  | _, _, .ssaPasses => r.ssaPasses
  | _, _, .buildBIR => .next r.buildBIR .done
  | _, _, .birPasses => r.birPasses
  | _, _, .emit => .next r.emit .done

/-- An ordered sequence of slots, indexed by its first and last carrier points. -/
inductive SlotSeq : Point → Point → Type where
  | nil {a : Point} : SlotSeq a a
  | cons {a b c : Point} (slot : RegistrySlot a b) (rest : SlotSeq b c) : SlotSeq a c

/-- The slots of a sequence, in order. -/
def SlotSeq.slots : {a b : Point} → SlotSeq a b → List AnySlot
  | _, _, .nil => []
  | _, _, .cons slot rest => ⟨_, _, slot⟩ :: rest.slots

/-- The registry fields a sequence reads, in order. -/
def SlotSeq.fields {a b : Point} (seq : SlotSeq a b) : List Lean.Name :=
  seq.slots.map fun s => s.slot.field

/-- The pipeline a slot sequence denotes: its slots' pipelines appended in order. -/
def SlotSeq.assemble {slice : Slice} {profile : Profile} (r : Registry slice profile) :
    {a b : Point} → SlotSeq a b → Pipeline (Carrier slice profile a) (Carrier slice profile b)
  | _, _, .nil => .done
  | _, _, .cons slot rest => pipelineAppend (slot.pipeline r) (rest.assemble r)

-- Realize the equation lemmas here, their owner (`Concrete.Chain.Witness` unfolds them).
#guard_msgs (drop info) in #print axioms RegistrySlot.pipeline.eq_1
#guard_msgs (drop info) in #print axioms SlotSeq.assemble.eq_1
#guard_msgs (drop info) in #print axioms SlotSeq.assemble.eq_2
#guard_msgs (drop info) in #print axioms SlotSeq.assemble.eq_def

/-- Append slot sequences. -/
def SlotSeq.append : {a b c : Point} → SlotSeq a b → SlotSeq b c → SlotSeq a c
  | _, _, _, .nil, rest => rest
  | _, _, _, .cons slot first, rest => .cons slot (first.append rest)

/-- The shared lowering slots before the emitter: the MIR passes, Memory lowering and passes, SSA
construction and passes, BIR construction and passes; then `rest`. -/
def loweringTo {b : Point} (rest : SlotSeq .bir b) : SlotSeq .mir b :=
  .cons .mirPasses <| .cons .lowerMemory <| .cons .memoryPasses <| .cons .buildSSA <|
  .cons .ssaPasses <| .cons .buildBIR <| .cons .birPasses rest

/-- The slots of a route up to the BIR the emitter reads, then `rest`. The checked prefix is the
lexer, parser, elaborator, admission and Core lowering; the unchecked prefix is the lexer, parser,
elaborator, eligibility, typing and unchecked lowering. Both continue with `loweringTo`. -/
def routeTo {b : Point} (route : Route) (rest : SlotSeq .bir b) : SlotSeq .source b :=
  match route with
  | .checked =>
    .cons .lexer <| .cons .parser <| .cons .elaborator <| .cons .admission <|
    .cons .lowerCore (loweringTo rest)
  | .unchecked =>
    .cons .lexer <| .cons .parser <| .cons .elaborator <| .cons .eligibility <|
    .cons .typing <| .cons .lowerUnchecked (loweringTo rest)

/-- The profile-selected emitter's slot alone. -/
def emitSlots : SlotSeq .bir .output := .cons .emit .nil

-- `SlotChainProof.realize_bir` unfolds `emitSlots`, so its equation lemma is realized here.
#guard_msgs (drop info) in #print axioms emitSlots.eq_1

/-- The slots of a route up to the BIR the emitter reads. -/
def birSlots (route : Route) : SlotSeq .source .bir := routeTo route .nil

/-- The descriptor's slot sequence of each route: the prefix to the BIR, then the emitter. -/
def routeSlots (route : Route) : SlotSeq .source .output := routeTo route emitSlots

theorem routeSlots_eq (route : Route) : routeSlots route = (birSlots route).append emitSlots := by
  cases route <;> rfl

theorem SlotSeq.assemble_append {slice : Slice} {profile : Profile} (r : Registry slice profile) :
    {a b c : Point} → (first : SlotSeq a b) → (rest : SlotSeq b c) →
      (first.append rest).assemble r = pipelineAppend (first.assemble r) (rest.assemble r)
  | _, _, _, .nil, _ => rfl
  | _, _, _, .cons slot first, rest => by
    simp only [SlotSeq.append, SlotSeq.assemble, assemble_append r first rest, pipelineAppend_assoc]

/-- **The descriptor is the sealed route construction.** For every registry bundle,
assembling a route's slot sequence gives exactly the registered pipeline of that route. -/
theorem assemble_routeSlots {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) :
    (routeSlots route).assemble (registry passes) = (Registry.pipeline passes route).pipeline := by
  cases route <;> rfl

end Concrete.Chain
