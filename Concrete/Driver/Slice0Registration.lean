import Concrete.Premises.Statements
import Concrete.Driver.Refines

/-!
# The registered Slice 0 chains

One descriptor (`ChainEntry`) per registered key (`registeredKeys`) owns everything the trust
report and the theorem-chain gate read about that key's chain:

* the executable bundle the chain is about (the instance's `passes`);
* for each slot of the route, one binding from which the theorem proving the slot's contract in
  the witness and the theorem the registry coverage records for it are both derived
  (`SlotBinding`);
* the named witness (the spine) of the route's slot sequence, the designated adapters the gate
  may unfold to reach the slot proofs, and the catalog premises the spine is conditional on,
  each with its proposition (`PremiseBinding`);
* the theorem derived from the spine, the shared composition it goes through, and the fixed
  statement it must have; and the driver theorem transferring it to the typed run of the key's
  selected instance, which `concrete build` executes, with its statement;
* the native continuation after the registered output: endpoint-indexed links (`NativeLink`)
  over one run of the chain's bundle at its route (`Concrete.Premises.NativeRun`), each a catalog
  premise or a registered gap whose fixed statement in `Concrete.Premises.Statements` is a
  proposition about that run.

`Concrete.Premises.stageCoverage`, the trusted-base chain lines, the axiom inventory of the
chain theorems and the theorem-chain gate (`scripts/checks/compiler/theorem_chain.lean`) are all
projected from `chains`. The gate checks this table against the actual proof terms, the sealed
registry (reflected independently), the catalog and its own closed gap allow-list.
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

/-- A catalog premise a chain is conditional on, with the proposition the spine's hypothesis
must apply to the chain's bundle. -/
structure PremiseBinding where
  id : String
  proposition : Lean.Name
  deriving Repr, BEq

/-- The artifact endpoints of the native continuation of one registered run
(`Concrete.Premises.NativeRun`): the input the run reads, its registered output, the exact module
pair `concrete build` writes for an LLVM output, and the image a pinned build of those bytes
links. -/
inductive NativePoint where
  | source | output | modules | image
  deriving DecidableEq, Repr

/-- A link of the native continuation, indexed by the artifacts it connects. Its statement is a
proposition about one run of the chain's bundle at the chain's route
(`Concrete.Premises.NativeLinkStatement`), so the artifacts and bytes at its endpoints are that
run's, and adjacent links share them. A premise link applies a catalog premise's proposition; a
gap link names its issue and its fixed statement and blocks composition at that link until a
later step discharges it. -/
inductive NativeLink : NativePoint → NativePoint → Type where
  | premise {a b : NativePoint} (id : String) (statement : Lean.Name) : NativeLink a b
  | gap {a b : NativePoint} (issue : String) (statement : Lean.Name) : NativeLink a b

/-- A link with its endpoints, for inventories. -/
structure AnyLink where
  source : NativePoint
  target : NativePoint
  link : NativeLink source target

/-- The issue and statement of a gap link. -/
def AnyLink.gap? (l : AnyLink) : Option (String × Lean.Name) :=
  match l.link with
  | .gap issue statement => some (issue, statement)
  | .premise _ _ => none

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
  premises : List PremiseBinding
  /-- The theorem giving the route's entry invariant from a successful run. -/
  ready : Lean.Name
  /-- The shared composition the root applies to the realized chain, if any. -/
  compose : Option Lean.Name
  /-- The theorem derived from the spine, and the fixed statement it must have. -/
  root : Lean.Name
  rootStatement : Lean.Name
  /-- The driver theorem transferring the root to the typed run of the key's selected instance
  (the run `concrete build` executes), and its statement. Every chain has one. -/
  driver : Lean.Name × Lean.Name
  /-- The continuation after the registered output. -/
  continuation : List AnyLink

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
    | .llvm => ``Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print)

/-- The printer premise of the LLVM chains. -/
def printPremise : PremiseBinding := ⟨"P_print", ``Concrete.Premises.P_registered_print⟩

/-- The LCB continuation of a run: ISS-0159's image obligation from the output to the image, and,
as a separate link from the source to the image, the bridge composing `registered_refines` with
it. Each statement is stated over the chain's own run, at any registered bundle. -/
def lcbContinuation : List AnyLink :=
  [⟨.output, .image, .gap "ISS-0159" ``Concrete.Premises.LCBImageGap⟩,
   ⟨.source, .image, .gap "ISS-0159" ``Concrete.Premises.LCBImageBridge⟩]

/-- The LLVM continuation of a run: ISS-0156's source composition to the exact module pair,
ISS-0157's module-to-image tool handoff, and ISS-0159's image obligation from the source to the
image. -/
def llvmContinuation : List AnyLink :=
  [⟨.source, .modules, .gap "ISS-0156" ``Concrete.Premises.LLVMSourceToModules⟩,
   ⟨.modules, .image, .gap "ISS-0157" ``Concrete.Premises.LLVMImageHandoffGap⟩,
   ⟨.source, .image, .gap "ISS-0159" ``Concrete.Premises.LLVMImageGap⟩]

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
      adapters := slice0Adapters, premises := [], ready := ``Concrete.Slice0EndToEnd.ready
      compose := some (match route with
        | .checked => ``Concrete.Chain.checked_refines
        | .unchecked => ``Concrete.Chain.unchecked_refines)
      root := ``Concrete.Slice0EndToEnd.registered_refines
      rootStatement := ``Concrete.Premises.Slice0SourceToLCB
      driver := (``Concrete.Driver.run_refines, ``Concrete.Premises.Slice0DriverRefines)
      continuation := lcbContinuation }
  | .llvm, route =>
    { key, passes := ``Concrete.Slice0EndToEnd.passes, binding := slice0Binding .llvm
      spine := match route with
        | .checked => ``Concrete.Slice0EndToEnd.checkedLLVMSpine
        | .unchecked => ``Concrete.Slice0EndToEnd.uncheckedLLVMSpine
      adapters := slice0Adapters, premises := [printPremise]
      ready := ``Concrete.Slice0EndToEnd.ready, compose := none
      root := ``Concrete.Slice0EndToEnd.registered_realizes_llvm
      rootStatement := ``Concrete.Premises.RegistryLLVMRealizes
      driver := (``Concrete.Driver.run_realizes_llvm, ``Concrete.Premises.Slice0DriverLLVMRealizes)
      continuation := llvmContinuation }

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

/-- The registration `concrete build` selects through: the Slice 0 claims, without a codec, since
the CLI records no evidence before step 7d.4 (ISS-0160), in format 0. -/
def cliClaims : ClaimRegistry (fun _ => Unit) := slice0Claims (fun _ => 0) ()

/-- The claim `concrete build` requests at a key. -/
def cliClaim (key : InstanceKey) : ClaimId := slice0Claim 0 key

/-- The CLI's selection at a Slice 0 key and a full profile is the registered instance
`concrete build` runs (`build_eq_phases`), with the key's claim. -/
theorem cliClaims_select (backend : BackendKind) (route : Route) (p : ProfileFor backend) :
    selectClaim cliClaims ⟨slice0, backend, route⟩ p (cliClaim ⟨slice0, backend, route⟩) =
      .ok ⟨slice0Instance backend route, cliClaim ⟨slice0, backend, route⟩, ()⟩ := by
  cases backend <;> cases route <;> rfl

/-- The theorems of a chain whose axioms the inventory records: the spine, the root, the shared
composition, the driver theorem and every slot's theorems. -/
def ChainEntry.theorems (entry : ChainEntry) : List Lean.Name :=
  [entry.spine, entry.root] ++ entry.compose.toList ++ [entry.driver.1] ++
    (routeSlots entry.key.route).slots.flatMap fun s =>
      [(entry.binding s).witness, (entry.binding s).coverage]

private def NativePoint.name : NativePoint → String
  | .source => "source"
  | .output => "output"
  | .modules => "modules"
  | .image => "image"

private def AnyLink.render (l : AnyLink) : String :=
  let ends := s!"{l.source.name} -> {l.target.name}"
  match l.link with
  | .premise id statement => s!"premise {id} {statement} ({ends})"
  | .gap issue statement => s!"gap {issue} {statement} ({ends})"

private def backendName : BackendKind → String
  | .lcb => "lcb"
  | .llvm => "llvm"

private def routeName : Route → String
  | .checked => "checked"
  | .unchecked => "unchecked"

/-- The trusted-base line of one chain: each slot of the route with its theorem, in pipeline
order, then the spine, its premises, the derived theorem and its statement, the driver theorem,
and the continuation. -/
def ChainEntry.line (entry : ChainEntry) : String :=
  let slots := (routeSlots entry.key.route).slots.map fun s =>
    let b := entry.binding s
    if b.witness == b.coverage then s!"{s.slot.field} {b.witness}"
    else s!"{s.slot.field} {b.witness} ({b.coverage})"
  let premises := if entry.premises.isEmpty then "" else
    s!" under {", ".intercalate (entry.premises.map (·.id))}"
  let driver := s!"; {entry.driver.1} transfers it to the driver's run"
  s!"chain slice {entry.key.slice.val} {backendName entry.key.backend} {routeName entry.key.route}: " ++
    " -> ".intercalate slots ++
    s!"; witness {entry.spine}{premises} derives {entry.root} : {entry.rootStatement}{driver}; then " ++
    "; ".intercalate (entry.continuation.map AnyLink.render)

end Concrete.Driver
