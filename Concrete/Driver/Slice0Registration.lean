import Concrete.Premises.Statements
import Concrete.PremiseCatalog
import Concrete.Driver.Refines
import Concrete.Driver.BytesRefines

/-!
# The registered Slice 0 chains

One descriptor (`ChainEntry`) per registered key (`registeredKeys`) owns what the trust report and
the theorem-chain gate read about that key's chain, and it is only a selector of proofs:

* the executable bundle the chain is about (the instance's `passes`);
* for each slot of the route, one binding from which the theorem proving the slot's contract in
  the witness and the theorem the registry coverage records for it are both derived
  (`SlotBinding`);
* the named witness (the spine) of the route's slot sequence, the designated adapters the gate
  may unfold to reach the slot proofs, and the ids of the catalog premises the spine is
  conditional on;
* the theorem derived from the spine and the fixed statement it must have; the driver theorem
  transferring it to the typed run of the key's selected instance, which `concrete build`
  executes, with its statement; and the root over the bytes `concrete build` reads, with its
  statement.

A registration supplies no composition and no continuation: every root is the chain composer
(`Concrete.Chain.compose`) applied to its spine, and the native continuation after the registered
output is the composer's own (`Concrete.Chain.Gaps`, reported from `Concrete.Chain.continuation`).

`Concrete.Premises.stageCoverage`, the trusted-base chain lines, the axiom inventory of the
chain theorems and the theorem-chain gate (`scripts/checks/compiler/theorem_chain.lean`) are all
projected from `chains`. The gate checks this table against the actual proof terms, the sealed
registry (reflected independently) and its own contracts and inventories.
-/

namespace Concrete.Driver

open Concrete.Interfaces Concrete.Chain ConcreteSpec.StageInterface

/-- What one slot of a chain is bound to, as one value indexed by the slot's kind, from which
both the witness theorem (`SlotBinding.witness`) and the registry coverage
(`SlotBinding.coverage`) are derived, so the two cannot disagree. At a stage slot it is the stage
theorem proving the slot's contract, which the coverage records. At a pass block it is the theorem
certifying the bundle's ordered pass list there; the coverage records the block's fixed soundness
from that certification (`passBlockContract`). -/
inductive SlotBinding : SlotKind → Type where
  | stage {edge : Edge} (theoremName : Lean.Name) : SlotBinding (.stage edge)
  | passes {k : IRPoint} (certified : Lean.Name) : SlotBinding (.passes k)

/-- The soundness of a pass block from the ordered certification of its members, on every bundle
(`Concrete.Premises.registeredMirPasses_sound` and its siblings). -/
def passBlockContract : IRPoint → Lean.Name
  | .mir => ``Concrete.Premises.registeredMirPasses_sound
  | .memory => ``Concrete.Premises.registeredMemoryPasses_sound
  | .ssa => ``Concrete.Premises.registeredSsaPasses_sound
  | .bir => ``Concrete.Premises.registeredBirPasses_sound

/-- The theorem the witness applies at the slot. -/
def SlotBinding.witness {kind : SlotKind} : SlotBinding kind → Lean.Name
  | .stage t => t
  | .passes c => c

/-- The theorem the registry coverage records for the slot. -/
def SlotBinding.coverage {kind : SlotKind} : SlotBinding kind → Lean.Name
  | .stage t => t
  | .passes (k := k) _ => passBlockContract k

/-- One registered chain. -/
structure ChainEntry where
  key : InstanceKey
  /-- The bundle of the chain, `(profile : Profile) → Passes key.slice profile`: the bundle
  the key's executable instance runs. -/
  passes : Lean.Name
  /-- The binding of each slot of the route. -/
  binding : (s : AnySlot) → SlotBinding s.slot.kind
  /-- The named witness of the route's slot sequence. -/
  spine : Lean.Name
  /-- The definitions and theorems the gate may unfold to reach the slot proofs. -/
  adapters : List Lean.Name
  /-- The catalog premises the spine is conditional on, in hypothesis order. -/
  premises : List Concrete.Premises.Key
  /-- The theorem the chain composer derives from the spine, and the fixed statement it must
  have. -/
  root : Lean.Name
  rootStatement : Lean.Name
  /-- The driver theorem transferring the root to the typed run of the key's selected instance
  (the run `concrete build` executes), and its statement. Every chain has one. -/
  driver : Lean.Name × Lean.Name
  /-- The root over the bytes `concrete build` reads (`BuildBytes`), and its statement: the driver
  transfer restated from the bytes through the CLI's own loading. Every chain of the CLI's
  registration has one (the theorem-chain gate requires it); a registration no CLI loads through
  has none. -/
  bytes : Option (Lean.Name × Lean.Name) := none

/-- The binding of each slot of the Slice 0 chains. The emitter's depends on the backend; every
pass block is certified by the production bundle's empty pass lists. -/
def slice0Binding (backend : BackendKind) : (s : AnySlot) → SlotBinding s.slot.kind
  | ⟨_, _, .lexer⟩ => .stage ``Concrete.Frontend.Validate.lexer_sound
  | ⟨_, _, .parser⟩ => .stage ``Concrete.Frontend.Validate.parser_sound
  | ⟨_, _, .elaborator⟩ => .stage ``Concrete.Frontend.Validate.elaborator_sound
  | ⟨_, _, .eligibility⟩ => .stage ``Concrete.Chain.eligibility_sound
  | ⟨_, _, .typing⟩ => .stage ``Concrete.Chain.typing_sound
  | ⟨_, _, .admission⟩ => .stage ``Concrete.IntegratedCore.admission_sound
  | ⟨_, _, .lowerCore⟩ => .stage ``Concrete.Core.LowerMIR.lowerCore_sound
  | ⟨_, _, .lowerUnchecked⟩ => .stage ``Concrete.Core.LowerMIR.lowerUnchecked_sound
  | ⟨_, _, .mirPasses⟩ => .passes ``Concrete.Slice0EndToEnd.passes_certified
  | ⟨_, _, .lowerMemory⟩ => .stage ``Concrete.Memory.Validate.lowerMemory_sound
  | ⟨_, _, .memoryPasses⟩ => .passes ``Concrete.Slice0EndToEnd.passes_certified
  | ⟨_, _, .buildSSA⟩ => .stage ``Concrete.Memory.ReferenceSSA.buildSSA_sound
  | ⟨_, _, .ssaPasses⟩ => .passes ``Concrete.Slice0EndToEnd.passes_certified
  | ⟨_, _, .buildBIR⟩ => .stage ``Concrete.BIR.Build.build_registered_sound
  | ⟨_, _, .birPasses⟩ => .passes ``Concrete.Slice0EndToEnd.passes_certified
  | ⟨_, _, .emit⟩ => .stage (match backend with
    | .lcb => ``Concrete.Backend.ValidateEmit.emit_sound_lcb
    | .llvm => ``Concrete.Premises.emit_sound_of_registered_print)

/-- The printer premise of the LLVM chains. -/
def printPremise : Concrete.Premises.Key := .image .llvmPrinter

private def slice0Adapters : List Lean.Name :=
  [``Concrete.Slice0EndToEnd.checkedSpine, ``Concrete.Slice0EndToEnd.uncheckedSpine,
   ``Concrete.Slice0EndToEnd.loweringSpine, ``Concrete.Slice0EndToEnd.lcbEmit,
   ``Concrete.Slice0EndToEnd.llvmEmit]

/-- The registered chain of a Slice 0 key. -/
def slice0Chain (key : InstanceKey) : ChainEntry :=
  match key.backend, key.route with
  | .lcb, route =>
    { key, passes := ``Concrete.Slice0EndToEnd.passes, binding := slice0Binding .lcb
      spine := match route with
        | .checked => ``Concrete.Slice0EndToEnd.checkedLCBSpine
        | .unchecked => ``Concrete.Slice0EndToEnd.uncheckedLCBSpine
      adapters := slice0Adapters, premises := []
      root := ``Concrete.Slice0EndToEnd.registered_refines
      rootStatement := ``Concrete.Premises.Slice0SourceToLCB
      driver := (``Concrete.Driver.run_refines, ``Concrete.Premises.Slice0DriverRefines)
      bytes := some (``Concrete.Driver.bytes_refines, ``Concrete.Premises.Slice0BytesToLCB) }
  | .llvm, route =>
    { key, passes := ``Concrete.Slice0EndToEnd.passes, binding := slice0Binding .llvm
      spine := match route with
        | .checked => ``Concrete.Slice0EndToEnd.checkedLLVMSpine
        | .unchecked => ``Concrete.Slice0EndToEnd.uncheckedLLVMSpine
      adapters := slice0Adapters, premises := [printPremise]
      root := ``Concrete.Slice0EndToEnd.registered_refines_llvm
      rootStatement := ``Concrete.Premises.Slice0SourceToLLVM
      driver := (``Concrete.Driver.run_refines_llvm, ``Concrete.Premises.Slice0DriverLLVMRefines)
      bytes := some (``Concrete.Driver.bytes_refines_llvm, ``Concrete.Premises.Slice0BytesToLLVM) }

/-- The registered chain of every registered key. -/
def chains : List ChainEntry := registeredKeys.map slice0Chain

/-! ### The Slice 0 claims -/

/-- The evidence version of the Slice 0 claims. -/
def slice0EvidenceVersion : Nat := 1

/-- The Slice 0 claim of `key` in `format`: the root statement its chain derives (`slice0Chain`)
and the Slice 0 evidence version. -/
def slice0Claim (format : Nat) (key : InstanceKey) : ClaimId :=
  ⟨key, (slice0Chain key).rootStatement, format, slice0EvidenceVersion⟩

/-- The Slice 0 registration over a Slice 0 codec of a codec family whose format is `format`: the
CLI's instance selection (`select`), and each Slice 0 key's claim in the codec's format. -/
def slice0Claims {Codec : Slice → Type} (format : {slice : Slice} → Codec slice → Nat)
    (codec : Codec slice0) : ClaimRegistry Codec where
  select := select
  claims key :=
    if h : key.slice = slice0 then
      some ⟨slice0Claim (format codec) key, cast (congrArg Codec h.symm) codec⟩
    else none
  format := format

/-- The registration `concrete build` selects through: the Slice 0 claims, without a codec, in format 0.
The selection runs the instance and its claim enters no record: the published receipts record the claim of
their own registration (`Native.Receipt.registry`) at the same key, in the library's record format. -/
def cliClaims : ClaimRegistry (fun _ => Unit) := slice0Claims (fun _ => 0) ()

/-- The claim `concrete build` requests at a key. -/
def cliClaim (key : InstanceKey) : ClaimId := slice0Claim 0 key

/-- The CLI's selection at a Slice 0 key and a full profile is the registered instance
`concrete build` runs (`build_eq_phases`), with the key's claim. -/
theorem cliClaims_select (backend : BackendKind) (route : Route) (p : ProfileFor backend) :
    selectClaim cliClaims ⟨slice0, backend, route⟩ p (cliClaim ⟨slice0, backend, route⟩) =
      .ok ⟨slice0Instance backend route, cliClaim ⟨slice0, backend, route⟩, ()⟩ := by
  cases backend <;> cases route <;> rfl

/-- **The CLI's build of either backend through the shared selection.** At the selection of the
first backend's checked key at its source profile, the source phase, then the target phase at the
selection of `backend`'s checked key at the production profile the target selects, is exactly
`build backend`: the two Slice 0 instances share their front end. This covers `concrete build`
when it builds both backends from one source phase. -/
theorem cliClaims_build (first backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (input : Source)
    {src : ClaimSelection (fun _ => Unit) ⟨slice0, first, .checked⟩ (sourceProfile first)}
    {sel : ClaimSelection (fun _ => Unit) ⟨slice0, backend, .checked⟩
      ⟨productionProfile backend target ssaWork imageStack, rfl⟩}
    (selectedSource : selectClaim cliClaims ⟨slice0, first, .checked⟩ (sourceProfile first)
      (cliClaim ⟨slice0, first, .checked⟩) = .ok src)
    (selected : selectClaim cliClaims ⟨slice0, backend, .checked⟩
      ⟨productionProfile backend target ssaWork imageStack, rfl⟩
      (cliClaim ⟨slice0, backend, .checked⟩) = .ok sel) :
    (src.sourcePhase input).bind sel.finish =
      build backend target ssaWork imageStack input := by
  rw [cliClaims_select] at selectedSource selected
  obtain rfl := Except.ok.inj selectedSource
  obtain rfl := Except.ok.inj selected
  refine ClaimSelection.shared_phases_eq_run _ _ ?_ ?_ input
  · exact front_production _ _
  · exact slice0Instance_uniform backend .checked

/-- The theorems of a chain whose axioms the inventory records: the spine, the root, the chain
composer, the driver theorem and every slot's theorems. -/
def ChainEntry.theorems (entry : ChainEntry) : List Lean.Name :=
  [entry.spine, entry.root, ``Concrete.Chain.compose, entry.driver.1] ++
    (routeSlots entry.key.route).slots.flatMap fun s =>
      [(entry.binding s).witness, (entry.binding s).coverage]

private def Gap.render {backend : BackendKind} (g : Gap backend) : String :=
  s!"gap {g.issue} {g.statement} ({g.source.name} -> {g.target.name})"

private def ProvedLink.render {backend : BackendKind} (l : ProvedLink backend) : String :=
  s!"proved {l.source.name} -> {l.target.name} under the hypotheses of {", ".intercalate (l.proofs.map toString)}" ++
    if l.composes.isEmpty then "" else s!" from {l.composes.render}"

private def backendName : BackendKind → String
  | .lcb => "lcb"
  | .llvm => "llvm"

private def routeName : Route → String
  | .checked => "checked"
  | .unchecked => "unchecked"

/-- The trusted-base line of one chain: each slot of the route with its theorem, in pipeline
order, then the spine, its premises, the derived theorem and its statement, the driver theorem,
and the backend's continuation: its gaps (`Concrete.Chain.continuation`) and proved links
(`Concrete.Chain.provedLinks`). -/
def ChainEntry.line (entry : ChainEntry) : String :=
  let slots := (routeSlots entry.key.route).slots.map fun s =>
    let b := entry.binding s
    if b.witness == b.coverage then s!"{s.slot.field} {b.witness}"
    else s!"{s.slot.field} {b.witness} ({b.coverage})"
  let premises := if entry.premises.isEmpty then "" else
    s!" under {", ".intercalate (entry.premises.map Concrete.Premises.Key.id)}"
  let driver := s!"; {entry.driver.1} transfers it to the driver's run"
  s!"chain slice {entry.key.slice.val} {backendName entry.key.backend} {routeName entry.key.route}: " ++
    " -> ".intercalate slots ++
    s!"; witness {entry.spine}{premises} derives {entry.root} : {entry.rootStatement} by " ++
    s!"Concrete.Chain.compose{driver}; then " ++
    "; ".intercalate ((continuation entry.key.backend).map Gap.render ++
      (provedLinks entry.key.backend).map ProvedLink.render)

end Concrete.Driver
