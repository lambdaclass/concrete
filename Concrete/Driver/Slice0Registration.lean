import Concrete.Slice0EndToEnd

/-!
# The registered Slice 0 chains

For each registered key (`registeredKeys`) this module records the chain the descriptor
expects: the canonical theorem bound to each registry slot of the route (`slotTheorem`), the
named spine that proves the route's slot sequence, the theorem derived from that spine, the
catalog premises the spine is conditional on, and the continuation after the registered output.
A continuation link is a catalog premise or a registered gap; a gap names its issue and, where
one is stated, its pinned Lean proposition.

`Concrete.Premises.stageCoverage`, the trusted-base chain lines and the theorem-chain gate
(`scripts/checks/compiler/theorem_chain.lean`) all read this one table. The gate checks it
against the spines' actual proof terms, the sealed registry and an independent inventory.
-/

namespace Concrete.Driver

open Concrete.Interfaces Concrete.Chain ConcreteSpec.StageInterface

/-- The canonical theorem bound to each slot of the Slice 0 spines. The emitter's depends on
the backend; every pass block is certified by the production bundle's empty pass lists. -/
def slotTheorem (backend : BackendKind) : {a b : Point} → RegistrySlot a b → Lean.Name
  | _, _, .lexer => ``Concrete.Frontend.Validate.lexer_sound
  | _, _, .parser => ``Concrete.Frontend.Validate.parser_sound
  | _, _, .elaborator => ``Concrete.Frontend.Validate.elaborator_sound
  | _, _, .eligibility => ``Concrete.Chain.eligibility_sound
  | _, _, .typing => ``Concrete.Chain.typing_sound
  | _, _, .admission => ``Concrete.IntegratedCore.admission_sound
  | _, _, .lowerCore => ``Concrete.Core.LowerMIR.lowerCore_sound
  | _, _, .lowerUnchecked => ``Concrete.Core.LowerMIR.lowerUnchecked_sound
  | _, _, .mirPasses => ``Concrete.Slice0EndToEnd.passes_certified
  | _, _, .lowerMemory => ``Concrete.Memory.Validate.lowerMemory_sound
  | _, _, .memoryPasses => ``Concrete.Slice0EndToEnd.passes_certified
  | _, _, .buildSSA => ``Concrete.Memory.ReferenceSSA.buildSSA_sound
  | _, _, .ssaPasses => ``Concrete.Slice0EndToEnd.passes_certified
  | _, _, .buildBIR => ``Concrete.BIR.Build.build_registered_sound
  | _, _, .birPasses => ``Concrete.Slice0EndToEnd.passes_certified
  | _, _, .emit => match backend with
    | .lcb => ``Concrete.Backend.ValidateEmit.emit_sound_lcb
    | .llvm => ``Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print

/-- A link of the continuation after the registered output. -/
inductive Link where
  /-- A named premise of the catalog. -/
  | premise (id : String)
  /-- A registered gap: its issue, what it owes, and its pinned proposition when one is
  stated. -/
  | gap (issue : String) (owes : String) (statement : Option Lean.Name)
  deriving Repr, BEq

/-- One registered chain. -/
structure ChainEntry where
  key : InstanceKey
  /-- The named witness of the route's slot sequence. -/
  spine : Lean.Name
  /-- The theorem derived from the spine. -/
  root : Lean.Name
  /-- The catalog premises the spine itself is conditional on. -/
  premises : List String
  /-- The continuation after the registered output, in order. -/
  continuation : List Link
  deriving Repr

/-- The issues whose gaps may appear in a continuation. A gap outside this list, or one in a
continuation the list does not assign it to, fails the gate. -/
def gapAllowList : List String := ["ISS-0156", "ISS-0157", "ISS-0159"]

private def lcbContinuation : List Link :=
  [.gap "ISS-0159"
    "the LCB image of the registered output and the bridge from registered_refines to its starting point"
    (some `Concrete.Premises.Slice0LCBImageGap)]

private def llvmContinuation : List Link :=
  [.gap "ISS-0156" "source-to-module composition of the registered LLVM output under P_print" none,
   .gap "ISS-0157" "the module-to-image tool handoff of the registered LLVM output" none,
   .gap "ISS-0159" "the LLVM image obligation" none]

private def spineOf : InstanceKey → Lean.Name
  | ⟨_, .lcb, .checked⟩ => ``Concrete.Slice0EndToEnd.checkedLCBSpine
  | ⟨_, .lcb, .unchecked⟩ => ``Concrete.Slice0EndToEnd.uncheckedLCBSpine
  | ⟨_, .llvm, .checked⟩ => ``Concrete.Slice0EndToEnd.checkedLLVMSpine
  | ⟨_, .llvm, .unchecked⟩ => ``Concrete.Slice0EndToEnd.uncheckedLLVMSpine

/-- The registered chain of every registered key. -/
def chains : List ChainEntry :=
  registeredKeys.map fun key => match key.backend with
    | .lcb => ⟨key, spineOf key, ``Concrete.Slice0EndToEnd.registered_refines, [], lcbContinuation⟩
    | .llvm =>
      ⟨key, spineOf key, ``Concrete.Slice0EndToEnd.registered_realizes_llvm, ["P_print"],
        llvmContinuation⟩

private def Link.render : Link → String
  | .premise id => s!"premise {id}"
  | .gap issue owes none => s!"gap {issue} ({owes}; no statement yet)"
  | .gap issue owes (some statement) => s!"gap {issue} {statement} ({owes})"

private def backendName : BackendKind → String
  | .lcb => "lcb"
  | .llvm => "llvm"

private def routeName : Route → String
  | .checked => "checked"
  | .unchecked => "unchecked"

/-- The trusted-base line of one chain: each slot of the route with its theorem, in pipeline
order, then the spine, its premises, the derived theorem and the continuation. -/
def ChainEntry.line (entry : ChainEntry) : String :=
  let slots := (routeSlots entry.key.route).slots.map fun s =>
    s!"{s.slot.field} {slotTheorem entry.key.backend s.slot}"
  let premises := if entry.premises.isEmpty then "" else
    s!" under {", ".intercalate entry.premises}"
  s!"chain slice {entry.key.slice.val} {backendName entry.key.backend} {routeName entry.key.route}: " ++
    " -> ".intercalate slots ++
    s!"; witness {entry.spine}{premises} derives {entry.root}; then " ++
    "; ".intercalate (entry.continuation.map Link.render)

end Concrete.Driver
