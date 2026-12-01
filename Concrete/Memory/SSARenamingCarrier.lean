import Concrete.Interfaces.Contracts
import Concrete.Memory.SSARenamingStateWF
import Concrete.Memory.SSARenamingStepChoice
import Concrete.Interfaces.Formation
import Concrete.Memory.Placement
import Concrete.Memory.Refinement

/-!
# The IR1 spike carriers (unsealed)

The local IR1 carriers the spike proves against, in one place so both the register-view
construction (`SSARenamingRegView`) and the simulation lemmas (`SSARenamingSpike`) can state
facts about them: the read mode, SSA destinations, CFG sites, synthetic and located lowered
ops (`RegOp`), the decoded register-view ops, `SpikeRegView`, the decoding of a lowered op into
the register view (`decodeRegOp`) and the register view's body lookup (`SpikeRegView.bodyAt`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

/-! ## 1. Local IR1 Carriers & `RegView` Semantics -/

/-- Explicit operand read mode carried by synthetic `load` instructions for exact 1-to-1
mirroring of `MemoryRead` on materialized operands. -/
inductive ReadMode where
  | copy
  | move
  deriving DecidableEq, Repr

def ReadMode.toMemoryRead {Ty : Type} {Literal : Ty → Type} {ty : Ty}
    (mode : ReadMode) (place : MemoryPlace Ty ty) : MemoryRead Ty Literal ty :=
  match mode with
  | .copy => .copy place
  | .move => .move place

/-- Unified SSA instruction destination: virtual scalar register or materialized place. -/
inductive SSADest (Ty : Type) : Ty → Type where
  | reg {ty : Ty} (value : SSAValue Ty ty) : SSADest Ty ty
  | place {ty : Ty} (place : Place Ty ty) : SSADest Ty ty

/-- Structural provenance for compiler-synthesized register operations. -/
inductive CFGSite where
  | entryPrologue (fn : FnId)
  | jumpEdge (fn : FnId) (source : BlockId) (target : BlockId)
  | jumpArg (fn : FnId) (source : BlockId) (target : BlockId) (index : Nat)
  | branchCond (fn : FnId) (source : BlockId)
  | branchYes (fn : FnId) (source : BlockId) (target : BlockId)
  | branchYesArg (fn : FnId) (source : BlockId) (target : BlockId) (index : Nat)
  | branchNo (fn : FnId) (source : BlockId) (target : BlockId)
  | branchNoArg (fn : FnId) (source : BlockId) (target : BlockId) (index : Nat)
  | returnVal (fn : FnId) (source : BlockId)
  | instOperand (fn : FnId) (source : BlockId) (instIndex : Nat) (operandIndex : Nat)
  deriving DecidableEq, Repr

/-- Compiler-synthesized register operations, excluded from `MemoryInst` by type.
`transfer` destinations are restricted to materialized `Place`s by type (virtual parameters
remain SSA block parameters). -/
inductive SyntheticInst {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (Place Ty)))
      (args : List (Sigma (SSARead Ty lang.literal)))
  | load (mode : ReadMode) {ty : Ty} (dst : SSAValue Ty ty) (src : Place Ty ty)

/-- Split-provenance register operation: lexical instructions carry `Origin`, while
synthesized glue carries `CFGSite` and cannot forge an `Origin` or trap. -/
inductive RegOp (Inst Synth : Type) where
  | located (origin : Origin) (instruction : Inst)
  | synthetic (site : CFGSite) (instruction : Synth)

/-- IR1 SSA instruction carrier (local to this spike): retains `checks` on `op`/`call`,
uses `SSADest`, has no register-to-register `bind` (a virtual move, Copy or linear, is a
renaming; interference-breaking copies happen only at block-parameter edges, through the
capture jump of `Concrete.Memory.SSARenamingEdgeSpike`), and omits `load` (in `SyntheticInst`) and `addWithOverflow` (BIR-only). -/
inductive SpikeSSAInst {Ty : Type} (lang : LoweringLanguage Ty) where
  | op {opcode : Operator} {types : List Ty} {ty : Ty} (dst : SSADest Ty ty)
      (op : lang.operation opcode types ty) (args : Args (SSARead Ty lang.literal) types)
      (checks : List OperationCheck := []) (addresses : List (Sigma (Place Ty)) := [])
  | destructure {ty : Ty} (src : SSAAggregate Ty ty)
      (bindings : List (FieldId × Sigma (SSADest Ty)))
  | assign {ty : Ty} (dst : Place Ty ty) (src : SSARead Ty lang.literal ty)
  | beginLifetime (place : PlaceId)
  | endLifetime (place : PlaceId)
  | call (callee : FnId) (dst : Option (Sigma (SSADest Ty)))
      (args : List (Sigma (SSARead Ty lang.literal))) (checks : List OperationCheck := [])

/-- Decoded synthetic operations in `SSA.memoryView` / `BIR.memoryView`.
`transfer` targets only materialized `Place`s by type. -/
inductive DecodedSynthetic {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (Place Ty)))
      (args : List (Sigma (MemoryRead Ty lang.literal)))
  | load (mode : ReadMode) {ty : Ty} (dst : MemoryPlace Ty ty) (src : MemoryPlace Ty ty)

abbrev MemoryViewOp {Ty : Type} (lang : LoweringLanguage Ty) :=
  RegOp (MemoryInst lang) (DecodedSynthetic lang)

/-- Local wrapper pairing the decoded `Memory` metadata (locals, storage, layouts,
mutableLocals, signatures, declarations — reusing the exact sealed `Memory` operations)
with `MemoryViewOp` block bodies. -/
structure SpikeRegView {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  metaView : Memory lang profile
  bodies : AList FnId (AList BlockId (List (MemoryViewOp lang)))

section Decode

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Decoding lowered ops -/

/-- Decode lowered argument reads into register-view reads at `base`. -/
def decodeArgs (base : Nat) :
    {types : List language.operands.Ty} →
    Args (SSARead language.operands.Ty lang.literal) types →
    Args (MemoryRead language.operands.Ty lang.literal) types
  | _, .nil => .nil
  | _, .cons r rest => .cons (BIR.registerRead base r) (decodeArgs base rest)


def decodeDest (base : Nat) {ty : language.operands.Ty} :
    SSADest language.operands.Ty ty → MemoryPlace language.operands.Ty ty
  | .reg v => BIR.register base v
  | .place p => ⟨p, .materialized⟩

def decodeInst (base : Nat) : SpikeSSAInst lang → MemoryInst lang
  | .op dst f args checks addrs =>
    .op (decodeDest base dst) f (decodeArgs base args) checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)
  | .destructure src bindings =>
    .destructure (match src with
      | .register v => BIR.register base v
      | .materialized p => ⟨p, .materialized⟩)
      (bindings.map fun b => (b.1, ⟨b.2.1, decodeDest base b.2.2⟩))
  | .assign dst src => .assign ⟨dst, .materialized⟩ (BIR.registerRead base src)
  | .beginLifetime p => .beginLifetime p
  | .endLifetime p => .endLifetime p
  | .call callee dst args checks =>
    .call callee (dst.map fun d => ⟨d.1, decodeDest base d.2⟩) (args.map (BIR.operand base)) checks

/-- Decode one lowered op into the register view at `base`. -/
def decodeRegOp (base : Nat) : RegOp (SpikeSSAInst lang) (SyntheticInst lang) → MemoryViewOp lang
  | .located o i => .located o (decodeInst base i)
  | .synthetic site (.transfer dests args) =>
    .synthetic site (.transfer dests (args.map (BIR.operand base)))
  | .synthetic site (.load mode dst src) =>
    .synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)

/-- The lowered body of block `b` of function `fn`. -/
def SpikeRegView.bodyAt (rv : SpikeRegView lang profile) (fn : FnId) (b : BlockId) :
    Option (List (MemoryViewOp lang)) :=
  (AList.lookup rv.bodies fn).bind fun bs => AList.lookup bs b

end Decode

end Concrete.Memory.SSARenamingSpike

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.ReadMode.toMemoryRead.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.decodeArgs.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.decodeArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.decodeDest.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.decodeInst.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingSpike.decodeRegOp.eq_1
