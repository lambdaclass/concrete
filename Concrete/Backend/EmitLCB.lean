import Concrete.Interfaces.Pipeline
import Concrete.Backend.LCBJob
import Concrete.Backend.LCBWordLemmas
import Concrete.Backend.Runtime
import LeanCompilerBackend.Verified.Job
import LeanCompilerBackend.AMD64
import LeanCompilerBackend.AArch64
import Concrete.Interfaces.Carriers
import Concrete.Interfaces.Formation

/-!
# Production pure LCB emitter and in-process assembler

Lowers any well-formed `Concrete.Interfaces.LegacyBIR` program targeting an LCB `Profile`
into a `Concrete.Interfaces.LCBInput`, and assembles verified `Source.Function` bodies
in process across `aarch64-macos`, `x86_64-linux`, and `aarch64-linux`.

* **Zero provisional BIR imports**: depends only on frozen `Concrete.Interfaces.Pipeline`,
  `Concrete.Backend.LCBJob`, `Concrete.Backend.LCBWordLemmas`, `Concrete.Backend.Runtime`,
  and `LeanCompilerBackend`.
* **Exact frozen refusal precedence** matching `Concrete.Interfaces.emitGuarded`:
  1. wrong backend (`profile.backend != .lcb` → `.unsupportedProfile`);
  2. hosted trap-word capacity (`LCBInput.trapCapacity < bir.sites.size` → `.resource`);
  3. single-job linking boundary (`bir.requiresLCBLinking` → `.lcbLinkingUnavailable`);
  4. frozen backend feature policy (`legacyFirstUnsupported` → `.unsupportedFeature`);
  5. emission (`emitUnvalidated`) and keyed `validateJob` validation (`emit` → `.invalidLCBJob`).
* **Canonical LCB source lowering**:
  - prunes unreachable blocks via `LegacyBIR.reachableBlocks` (admitting unreachable calls);
  - inserts a synthetic entry trampoline at block `0` whenever `graph.entry` has reachable
    predecessors (so block `0` is never a jump target and has empty `phis`);
  - splits same-target parameterized branches into fresh 0-instruction split blocks so `phi`
    incoming lists have distinct, canonically ordered predecessor block indices;
  - expands `.read` via `wordIns (.copy _)`, `.arithmetic (.plain | .wrapping) (.add | .sub | .mul)`
    via `LCBWordLemmas.wrapExpansion`, and `.addWithOverflow` via
    `LCBWordLemmas.checkedOpExpansion .add`;
  - builds validated, uniquely named `additionalJobs` for all non-entry functions in `bir.functions`
    (guaranteed unreachable from `bir.entry` when `bir.requiresLCBLinking = false`).

No theorem uses `sorry`; any `Classical.choice` dependency comes only from the pinned LCB
`validateJob`/`compileFunction` definitions.
-/

namespace Concrete.Backend.EmitLCB

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces
open Concrete.Backend.LCBWordLemmas
open Concrete.Backend.Runtime (indexed)
open LeanCompilerBackend (Width)
open LeanCompilerBackend.Verified

/-- Abbreviation for a BIR CFG block. -/
abbrev BIRBlock {Ty : Type} (lang : LoweringLanguage Ty) :=
  Block (Sigma (LegacySSAValue Ty)) (LocatedOp (LegacySSAInst lang))
    (LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool))

/-- Abbreviation for a BIR CFG edge carrying typed SSA reads. -/
abbrev BIREdge {Ty : Type} (lang : LoweringLanguage Ty) :=
  CFGEdge (Sigma (LegacySSARead Ty lang.literal))

/-- Rule identifier cited when an off-domain (non-`LegacyBIR.WF`) input fails structural lowering. -/
def invalidInputRule : RuleId := ⟨`Concrete.Interfaces.BIR.WF, 1⟩

/-- Rule identifier cited when `emit`/`emitUnvalidated` is invoked directly on a non-LCB profile. -/
def wrongBackendRule : RuleId := ⟨``BackendPolicy.Backend.lcb, 1⟩

/-! ## Diagnostics and runtime input -/

/-- Resolve every trap entry in `bir.sites` to its canonical newline-terminated
diagnostic line in `bir.project`. -/
def siteDiagnostics {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) : Option (List String) :=
  bir.sites.toList.mapM fun entry => entry.diagnosticLine bir.project

/-- Build the UTF-8 QBE runtime input from ordered diagnostic lines. -/
def runtimeBytes (diagnostics : List String) : ByteArray :=
  (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8

/-! ## Pure decimal helper symbols and validated unreachable-helper jobs -/

private def natDigitsRev : Nat → List Char
  | 0 => []
  | n + 1 => Nat.digitChar ((n + 1) % 10) :: natDigitsRev ((n + 1) / 10)

private def parseBytesRev : List UInt8 → Nat
  | [] => 0
  | b :: bs => (b.toNat - 48) + 10 * parseBytesRev bs

/-- Canonical decimal string for a natural number, with a constructive left inverse. -/
def helperDecimal (n : Nat) : String :=
  match n with
  | 0 => "0"
  | n + 1 => String.ofList (natDigitsRev (n + 1)).reverse

/-- Canonical unique symbol name for the `idx`-th non-entry function job. -/
def helperSymbolName (idx : Nat) : String :=
  "concrete_fn_" ++ helperDecimal idx

/-- Canonical symbol for the `idx`-th non-entry function job. -/
def helperSymbol (idx : Nat) : Symbol :=
  { namespaceName := "concrete", name := helperSymbolName idx, exported := false }

/-- Minimal valid LCB `Source.Function` body for an unreachable non-entry helper job. -/
def unreachableHelperBody : Source.Function :=
  { resultWidth := .word
    parameters := #[]
    valueWidths := #[]
    blocks := #[{ phis := #[], instructions := #[], terminator := .ret (.literal (exitWord 0)) }] }

/-- Validated LCB `FunctionJob` for the `idx`-th unreachable non-entry function. -/
def helperJob (idx : Nat) : FunctionJob :=
  { code := { symbol := helperSymbol idx
              body := unreachableHelperBody
              abi := planAbi unreachableHelperBody
              layout := planFrame unreachableHelperBody } }

/-- Build one keyed placeholder job for each non-entry function, in function table order. -/
private def additionalJobsFor {A : Type} (entry : FnId) (functions : AList FnId A) :
    AList FnId FunctionJob :=
  let helpers := functions.filter fun fn => fn.1 != entry
  (indexed helpers).map fun (idx, fn, _) => (fn, helperJob idx)

/-- Commit 5 deletes this wrapper with the legacy emitter. -/
def buildAdditionalJobs {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) : AList FnId FunctionJob :=
  additionalJobsFor bir.entry bir.functions

/-! ## Scalar operations and literals -/

/-- Map a supported Core `MachineOp` (plain or wrapping add/sub/mul) to its `WrapOp`. -/
def wrapOpOfMachineOp : MachineOp → Option WrapOp
  | .plain .add | .wrapping .add => some .add
  | .plain .sub | .wrapping .sub => some .sub
  | .plain .mul | .wrapping .mul => some .mul
  | _ => none

/-- Decode a Core literal in `language` into its 32-bit LCB `Source.Value`. -/
def decodeLiteralWord (language : CoreLanguage) {ty : language.operands.Ty}
    (lit : Literal language.operands.Ty ty) : Option Source.Value :=
  (language.literal ty lit.encoding).map fun v =>
    match language.valueShape ▸ v with
    | .scalar (.int _ n) => word n
    | .scalar (.bool b) => boolWord b
    | .scalar (.char c) => word (Int.ofNat c.val.toNat)
    | .scalar .unit | .other _ => word 0

/-! ## Legacy reachable-block normalization for LCB's canonical source profile

Commit 5 deletes this normalization, numbering and encoder kernel with the legacy entry. -/

/-- Normalized block terminator using dense `0 .. blocks.length - 1` block indices. -/
inductive NormTerm {Ty : Type} (lang : LoweringLanguage Ty) where
  | ret (value : Option (Sigma (LegacySSARead Ty lang.literal)))
  | trap (slot : TrapIndex)
  | jump (target : Nat) (args : List (Sigma (LegacySSARead Ty lang.literal)))
  | jumpEntryParams (target : Nat) (paramCount : Nat)
  | branch (test : LegacySSARead Ty lang.literal lang.bool)
      (yes : Nat) (yesArgs : List (Sigma (LegacySSARead Ty lang.literal)))
      (no : Nat) (noArgs : List (Sigma (LegacySSARead Ty lang.literal)))

/-- One block of the normalized LCB lowering graph. -/
structure NormBlock {Ty : Type} (lang : LoweringLanguage Ty) where
  sourceId : Option BlockId
  params : List (Sigma (LegacySSAValue Ty))
  body : List (LocatedOp (LegacySSAInst lang))
  term : NormTerm lang

/-- Normalized, reachable-only CFG with entry trampoline (when needed) and split edges. -/
structure NormGraph {Ty : Type} (lang : LoweringLanguage Ty) where
  paramCount : Nat
  entryHasPreds : Bool
  blocks : List (NormBlock lang)

/-- Ordered list of blocks reachable from `graph.entry`, placing the entry block first
and preserving stored order for all other reachable blocks. -/
def orderedReachableBlocks {Ty : Type} {lang : LoweringLanguage Ty} (graph : LegacyBIRGraph lang) :
    Option (List (BIRBlock lang)) :=
  match graph.blocks.toList.find? (·.id == graph.entry) with
  | none => none
  | some entryBlk =>
    let rIds := LegacyBIR.reachableBlocks graph
    let rest := graph.blocks.toList.filter fun blk =>
      blk.id != graph.entry && rIds.contains blk.id
    some (entryBlk :: rest)

/-- Whether any reachable block has an outgoing CFG edge targeting `targetId`. -/
def hasIncomingEdge {Ty : Type} {lang : LoweringLanguage Ty}
    (blocks : List (BIRBlock lang)) (targetId : BlockId) : Bool :=
  blocks.any fun blk => blk.ending.successors.any fun edge => edge.target == targetId

/-- Look up whether `targetId` in `blocks` declares at least one block parameter. -/
def targetHasParams {Ty : Type} {lang : LoweringLanguage Ty}
    (blocks : List (BIRBlock lang)) (targetId : BlockId) : Bool :=
  match blocks.find? (·.id == targetId) with
  | some tgt => !tgt.params.isEmpty
  | none => false

/-- Dense index map for real reachable blocks, shifted by `offset` (`1` when an entry
trampoline sits at block `0`, `0` otherwise). -/
def blockIndexTable {Ty : Type} {lang : LoweringLanguage Ty} (offset : Nat)
    (blocks : List (BIRBlock lang)) : AList BlockId Nat :=
  (indexed blocks).map fun (idx, blk) => (blk.id, offset + idx)

/-- Synthetic edge-split block created for same-target parameterized branches. -/
structure SplitEdge {Ty : Type} (lang : LoweringLanguage Ty) where
  predIndex : Nat
  splitIndex : Nat
  targetId : BlockId
  targetIndex : Nat
  arguments : List (Sigma (LegacySSARead Ty lang.literal))

/-- Collect all synthetic split blocks needed for same-target parameterized branches. -/
def collectSplitEdges {Ty : Type} {lang : LoweringLanguage Ty} (offset : Nat)
    (blocks : List (BIRBlock lang)) (indices : AList BlockId Nat) :
    List (SplitEdge lang) :=
  let rec go : List (Nat × BIRBlock lang) → Nat → List (SplitEdge lang) → List (SplitEdge lang)
    | [], _, revAcc => revAcc.reverse
    | (j, blk) :: rest, nextIdx, revAcc =>
      match blk.ending with
      | .branch _ yes no =>
        if yes.target == no.target && targetHasParams blocks yes.target then
          match AList.lookup indices yes.target with
          | some tgtIdx =>
            go rest (nextIdx + 1) (⟨offset + j, nextIdx, yes.target, tgtIdx, no.arguments⟩ :: revAcc)
          | none => go rest nextIdx revAcc
        else
          go rest nextIdx revAcc
      | _ => go rest nextIdx revAcc
  go (indexed blocks) (offset + blocks.length) []

/-- Normalize one `LegacyBIRTerm` to a dense-indexed `NormTerm`. -/
def normalizeTerm {Ty : Type} {lang : LoweringLanguage Ty}
    (indices : AList BlockId Nat) (splits : List (SplitEdge lang)) (predIdx : Nat)
    (ending : LegacyBIRTerm (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) :
    Except StageFailure (NormTerm lang) :=
  match ending with
  | .ret v => .ok (.ret v)
  | .trap slot => .ok (.trap slot)
  | .jump edge =>
    match AList.lookup indices edge.target with
    | some tgtIdx => .ok (.jump tgtIdx edge.arguments)
    | none => .error (.invalidInput invalidInputRule)
  | .branch test yes no =>
    match AList.lookup indices yes.target, AList.lookup indices no.target with
    | some yesIdx, some rawNoIdx =>
      match splits.find? (·.predIndex == predIdx) with
      | some sp => .ok (.branch test yesIdx yes.arguments sp.splitIndex [])
      | none => .ok (.branch test yesIdx yes.arguments rawNoIdx no.arguments)
    | _, _ => .error (.invalidInput invalidInputRule)

/-- Normalize one reachable `(j, blk)` into a `NormBlock`. -/
def normalizeBlock {Ty : Type} {lang : LoweringLanguage Ty} (offset : Nat)
    (indices : AList BlockId Nat) (splits : List (SplitEdge lang))
    (pair : Nat × BIRBlock lang) : Except StageFailure (NormBlock lang) := do
  let term ← normalizeTerm indices splits (offset + pair.1) pair.2.ending
  return { sourceId := some pair.2.id, params := pair.2.params, body := pair.2.body, term := term }

/-- Normalize a `LegacyBIRGraph` into a `NormGraph` satisfying LCB's CFG structural invariants. -/
def normalizeGraph {Ty : Type} {lang : LoweringLanguage Ty} (graph : LegacyBIRGraph lang) :
    Except StageFailure (NormGraph lang) := do
  let some blocks := orderedReachableBlocks graph
    | throw (.invalidInput invalidInputRule)
  let paramCount := match blocks with
    | entryBlk :: _ => entryBlk.params.length
    | [] => 0
  let entryHasPreds := hasIncomingEdge blocks graph.entry
  let offset := if entryHasPreds then 1 else 0
  let indices := blockIndexTable offset blocks
  let splits := collectSplitEdges offset blocks indices
  let realBlocks ← (indexed blocks).mapM (normalizeBlock offset indices splits)
  let splitBlocks : List (NormBlock lang) := splits.map fun sp =>
    { sourceId := none, params := [], body := [], term := .jump sp.targetIndex sp.arguments }
  let trampoline : List (NormBlock lang) :=
    if entryHasPreds then
      [{ sourceId := none, params := [], body := [], term := .jumpEntryParams 1 paramCount }]
    else []
  return { paramCount, entryHasPreds, blocks := trampoline ++ realBlocks ++ splitBlocks }

/-! ## Canonical LCB value numbering -/

/-- Number of LCB `Source.Instruction`s emitted for one `LegacySSAInst`. -/
def instWidth {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → Nat
  | @LegacySSAInst.op _ _ .read .. => 1
  | @LegacySSAInst.op _ _ (.arithmetic _) .. => 4
  | .addWithOverflow .. => 6
  | _ => 0

/-- Register definitions `(regId, offset)` introduced by one `LegacySSAInst`. -/
def instDefs {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → List (Nat × Nat)
  | @LegacySSAInst.op _ _ .read _ _ dst .. => [(dst.id, 0)]
  | @LegacySSAInst.op _ _ (.arithmetic _) _ _ dst .. => [(dst.id, 3)]
  | .addWithOverflow _ dst flag .. => [(dst.id, 3), (flag.id, 5)]
  | _ => []

/-- Intermediate (unnamed) value offsets introduced by one `LegacySSAInst`. -/
def instInterOffsets {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → List Nat
  | @LegacySSAInst.op _ _ .read .. => []
  | @LegacySSAInst.op _ _ (.arithmetic _) .. => [0, 1, 2]
  | .addWithOverflow .. => [0, 1, 2, 4]
  | _ => []

/-- Number of `Source.Phi` nodes emitted in block `j` (block `0` never has phis). -/
def blockPhiCount {Ty : Type} {lang : LoweringLanguage Ty} (j : Nat) (blk : NormBlock lang) : Nat :=
  if j == 0 then 0 else blk.params.length

/-- Number of LCB values defined by block `j`. -/
def blockSize {Ty : Type} {lang : LoweringLanguage Ty} (j : Nat) (blk : NormBlock lang) : Nat :=
  blockPhiCount j blk + (blk.body.map fun op => instWidth op.instruction).sum

/-- First LCB value id defined in block `j`. -/
def blockBase {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) (j : Nat) : Nat :=
  norm.paramCount + (((indexed norm.blocks).take j).map fun (idx, blk) => blockSize idx blk).sum

/-- Offset of instruction `i`'s first value within block `j`. -/
def instBase {Ty : Type} {lang : LoweringLanguage Ty} (j : Nat) (blk : NormBlock lang) (i : Nat) :
    Nat :=
  blockPhiCount j blk + ((blk.body.take i).map fun op => instWidth op.instruction).sum

/-- Total number of LCB values in `norm` (parameters plus all block phis and instructions). -/
def valueCount {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : Nat :=
  norm.paramCount + ((indexed norm.blocks).map fun (idx, blk) => blockSize idx blk).sum

/-- Association list mapping every BIR register id defined in `norm` to its LCB `Source.ValueId`. -/
def regIds {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : AList Nat Nat :=
  (indexed norm.blocks).flatMap fun (j, blk) =>
    let paramIds := (indexed blk.params).map fun (k, ⟨_, reg⟩) =>
      (reg.id, if j == 0 then k else blockBase norm j + k)
    let bodyIds := (indexed blk.body).flatMap fun (i, op) =>
      (instDefs op.instruction).map fun (r, off) => (r, blockBase norm j + instBase j blk i + off)
    paramIds ++ bodyIds

/-- All intermediate (non-register) LCB value ids in `norm`. -/
def intermediates {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : List Nat :=
  (indexed norm.blocks).flatMap fun (j, blk) =>
    (indexed blk.body).flatMap fun (i, op) =>
      (instInterOffsets op.instruction).map fun off => blockBase norm j + instBase j blk i + off

/-- Look up the LCB `Source.ValueId` assigned to BIR register `r`. -/
def regId {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) (r : Nat) :
    Option Source.ValueId :=
  AList.lookup (regIds norm) r

/-- Executable numbering invariant check for simulation/validation consumers. -/
def numberingOk {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : Bool :=
  let ids := regIds norm
  let slots := List.map Prod.snd ids
  decide (List.map Prod.fst ids).Nodup && decide slots.Nodup &&
    slots.all (· < valueCount norm) && (intermediates norm).all (· < valueCount norm) &&
    (intermediates norm).all fun m => !slots.contains m

/-! ## Operand, phi, instruction, terminator, and function lowering -/

/-- Lower a typed `LegacySSARead` to an LCB `Source.Operand`. -/
def emitRead (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) {ty : language.operands.Ty} :
    LegacySSARead language.operands.Ty lang.literal ty → Except StageFailure Source.Operand
  | .value v =>
    match regId norm v.id with
    | some id => .ok (.local id)
    | none => .error (.invalidInput invalidInputRule)
  | .literal lit =>
    match decodeLiteralWord language lit with
    | some val => .ok (.literal val)
    | none => .error (.invalidInput invalidInputRule)

/-- Incoming phi operand choice from a single predecessor edge into target block `targetIdx`. -/
inductive PhiEdgeArg {Ty : Type} (lang : LoweringLanguage Ty) where
  | reads (args : List (Sigma (LegacySSARead Ty lang.literal)))
  | entryParam (count : Nat)

/-- Incoming edges targeting `targetIdx` from block `predIdx`. -/
def edgesTo {Ty : Type} {lang : LoweringLanguage Ty} (targetIdx predIdx : Nat) :
    NormTerm lang → List (Nat × PhiEdgeArg lang)
  | .jump t args => if t == targetIdx then [(predIdx, .reads args)] else []
  | .jumpEntryParams t count => if t == targetIdx then [(predIdx, .entryParam count)] else []
  | .branch _ y yArgs n nArgs =>
    (if y == targetIdx then [(predIdx, .reads yArgs)] else []) ++
    (if n == targetIdx then [(predIdx, .reads nArgs)] else [])
  | .ret _ | .trap _ => []

/-- All incoming edges into block `targetIdx`, in strictly increasing predecessor index order. -/
def incomingEdges {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang)
    (targetIdx : Nat) : List (Nat × PhiEdgeArg lang) :=
  (indexed norm.blocks).flatMap fun (predIdx, blk) => edgesTo targetIdx predIdx blk.term

/-- Emit the `k`-th `Source.Phi` of block `j` (`j > 0`). -/
def emitPhi (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) (j k : Nat) : Except StageFailure Source.Phi := do
  let arms ← (incomingEdges norm j).mapM fun (predIdx, edgeArg) => do
    let opnd ← match edgeArg with
      | .entryParam count =>
        if k < count then .ok (.local k) else .error (.invalidInput invalidInputRule)
      | .reads args =>
        match args[k]? with
        | some ⟨_, read⟩ => emitRead language norm read
        | none => .error (.invalidInput invalidInputRule)
    return (predIdx, opnd)
  return { destination := blockBase norm j + k, width := .word, incoming := arms.toArray }

/-- Emit the LCB `Source.Instruction` expansion of one `LegacySSAInst` starting at value id `base`. -/
def emitInst (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) (base : Nat) (inst : LegacySSAInst lang) :
    Except StageFailure (List Source.Instruction) :=
  match inst with
  | @LegacySSAInst.op _ _ opcode _ ty _ _ args addresses =>
    if !addresses.isEmpty then
      .error (.invalidInput invalidInputRule)
    else match opcode with
      | .read =>
        match args with
        | .cons arg rest =>
          match rest with
          | .nil => do
            let arg' ← emitRead language norm arg
            return [wordIns base (.copy arg')]
          | .cons _ _ => .error (.invalidInput invalidInputRule)
        | .nil => .error (.invalidInput invalidInputRule)
      | .arithmetic mOp =>
        match wrapOpOfMachineOp mOp with
        | none => .error (.invalidInput invalidInputRule)
        | some wOp =>
          match language.scalarType ty with
          | some (.int t) =>
            if !inWordProfile t then
              .error (.invalidInput invalidInputRule)
            else match args with
              | .cons lhs r1 =>
                match r1 with
                | .cons rhs r2 =>
                  match r2 with
                  | .nil => do
                    let lhs' ← emitRead language norm lhs
                    let rhs' ← emitRead language norm rhs
                    return wrapExpansion wOp t base lhs' rhs'
                  | .cons _ _ => .error (.invalidInput invalidInputRule)
                | .nil => .error (.invalidInput invalidInputRule)
              | .nil => .error (.invalidInput invalidInputRule)
          | _ => .error (.invalidInput invalidInputRule)
      | .named _ => .error (.invalidInput invalidInputRule)
  | .addWithOverflow t _ _ lhs rhs =>
    if !inWordProfile t then
      .error (.invalidInput invalidInputRule)
    else do
      let lhs' ← emitRead language norm lhs
      let rhs' ← emitRead language norm rhs
      return checkedOpExpansion .add t base lhs' rhs'
  | .load .. | .store .. | .beginLifetime _ | .endLifetime _ | .destructure .. | .call .. =>
    .error (.invalidInput invalidInputRule)

/-- Emit the LCB `Source.Terminator` for a normalized block terminator. -/
def emitTerm (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) : NormTerm lang → Except StageFailure Source.Terminator
  | .ret none => .ok (.ret (.literal (exitWord 0)))
  | .ret (some ⟨_, arg⟩) => do
    let arg' ← emitRead language norm arg
    return .ret arg'
  | .trap slot => .ok (.ret (.literal (trapWord slot.index)))
  | .jump tgt _ => .ok (.jump tgt)
  | .jumpEntryParams tgt _ => .ok (.jump tgt)
  | .branch test yes _ no _ => do
    let test' ← emitRead language norm test
    return .branch test' yes no

/-- Emit one LCB `Source.Block` from normalized block `(j, blk)`. -/
def emitBlock (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) (pair : Nat × NormBlock lang) :
    Except StageFailure Source.Block := do
  let j := pair.1
  let blk := pair.2
  let phis ← if j == 0 then Except.ok [] else (indexed blk.params).mapM fun p => emitPhi language norm j p.1
  let insts ← (indexed blk.body).mapM fun p =>
    emitInst language norm (blockBase norm j + instBase j blk p.1) p.2.instruction
  let term ← emitTerm language norm blk.term
  return { phis := phis.toArray, instructions := insts.flatten.toArray, terminator := term }

/-- Lower a `LegacyBIRGraph` into an LCB `Source.Function` (prior to `validateJob`). -/
def adaptGraph (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (graph : LegacyBIRGraph lang) : Except StageFailure Source.Function := do
  let norm ← normalizeGraph graph
  let blocks ← (indexed norm.blocks).mapM (emitBlock language norm)
  return { resultWidth := .word
           parameters := Array.replicate norm.paramCount .word
           valueWidths := Array.replicate (valueCount norm) .word
           blocks := blocks.toArray }

/-! ## Production LCB emitter (`emitUnvalidated`, `validateJobs`, `emit`) -/

/-- Validate the body job and every additional helper job of an `LCBInput`.
Matches `Concrete.Interfaces.LCBInput.validateJobs` exactly. -/
def validateJobs {profile : Profile} (output : LCBInput profile) :
    Except CompileError Unit := do
  validateJob (LCBJob.lcbFunctionJob output.body)
  output.additionalJobs.forM fun pair => validateJob pair.2

/-- Emit an `LCBInput` enforcing backend kind, trap capacity, linking boundary, and
`legacyFirstUnsupported`, prior to `validateJobs`. Wired into `PassFunctions.emit` so
`emitGuarded` (and `PassFunctions.emitEntry.refusal` Case 4) can separate `LCBEncoding`
from `validateJobs` failures. -/
def emitUnvalidated {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) :
    Except StageFailure (LCBInput profile) := do
  if profile.backend != .lcb then
    throw (.unsupportedProfile wrongBackendRule)
  if LCBInput.trapCapacity < bir.sites.size then
    throw (.resource (LCBInput.trapCapacityRefusal bir.sites.size))
  if bir.requiresLCBLinking then
    throw .lcbLinkingUnavailable
  match legacyFirstUnsupported (language := language) bir with
  | some cause => throw (.unsupportedFeature profile cause)
  | none =>
    let some diagnostics := siteDiagnostics bir
      | throw (.invalidInput invalidInputRule)
    let some (_, graph) := AList.lookup bir.functions bir.entry
      | throw (.invalidInput invalidInputRule)
    let body ← adaptGraph language graph
    return { body := body
             additionalJobs := buildAdditionalJobs bir
             sites := bir.sites
             runtimeInput := runtimeBytes diagnostics }

/-- Full production LCB emitter: runs `emitUnvalidated` and then `validateJobs`, matching
`Concrete.Interfaces.emitGuarded EmitLCB.emitUnvalidated` exactly on `.lcb` profiles. -/
def emit {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) :
    Except StageFailure (LCBInput profile) := do
  let output ← emitUnvalidated (language := language) bir
  (validateJobs output).mapError StageFailure.invalidLCBJob
  return output

namespace Final

abbrev BIRBlock {Ty : Type} (lang : LoweringLanguage Ty) :=
  Block (Sigma (SSAValue Ty)) (SSAOp lang)
    (BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool))

/-! ## Reachable-block normalization for LCB's canonical source profile -/

/-- Normalized block terminator using dense `0 .. blocks.length - 1` block indices. -/
inductive NormTerm {Ty : Type} (lang : LoweringLanguage Ty) where
  | ret (value : Option (Sigma (SSARead Ty lang.literal)))
  | trap (slot : TrapIndex)
  | jump (target : Nat) (args : List (Sigma (SSARead Ty lang.literal)))
  | jumpEntryParams (target : Nat) (paramCount : Nat)
  | branch (test : SSARead Ty lang.literal lang.bool)
      (yes : Nat) (yesArgs : List (Sigma (SSARead Ty lang.literal)))
      (no : Nat) (noArgs : List (Sigma (SSARead Ty lang.literal)))

/-- One block of the normalized LCB lowering graph. -/
structure NormBlock {Ty : Type} (lang : LoweringLanguage Ty) where
  sourceId : Option BlockId
  params : List (Sigma (SSAValue Ty))
  body : List (SSAOp lang)
  term : NormTerm lang

/-- Normalized, reachable-only CFG with entry trampoline (when needed) and split edges. -/
structure NormGraph {Ty : Type} (lang : LoweringLanguage Ty) where
  paramCount : Nat
  entryHasPreds : Bool
  blocks : List (NormBlock lang)

/-- Ordered list of blocks reachable from `graph.entry`, placing the entry block first
and preserving stored order for all other reachable blocks. -/
def orderedReachableBlocks {Ty : Type} {lang : LoweringLanguage Ty} (graph : BIRGraph lang) :
    Option (List (BIRBlock lang)) :=
  match graph.blocks.toList.find? (·.id == graph.entry) with
  | none => none
  | some entryBlk =>
    let rIds := BIR.reachableBlocks graph
    let rest := graph.blocks.toList.filter fun blk =>
      blk.id != graph.entry && rIds.contains blk.id
    some (entryBlk :: rest)

/-- Whether any reachable block has an outgoing CFG edge targeting `targetId`. -/
def hasIncomingEdge {Ty : Type} {lang : LoweringLanguage Ty}
    (blocks : List (BIRBlock lang)) (targetId : BlockId) : Bool :=
  blocks.any fun blk => blk.ending.successors.any fun edge => edge.target == targetId

/-- Look up whether `targetId` in `blocks` declares at least one block parameter. -/
def targetHasParams {Ty : Type} {lang : LoweringLanguage Ty}
    (blocks : List (BIRBlock lang)) (targetId : BlockId) : Bool :=
  match blocks.find? (·.id == targetId) with
  | some tgt => !tgt.params.isEmpty
  | none => false

/-- Dense index map for real reachable blocks, shifted by `offset` (`1` when an entry
trampoline sits at block `0`, `0` otherwise). -/
def blockIndexTable {Ty : Type} {lang : LoweringLanguage Ty} (offset : Nat)
    (blocks : List (BIRBlock lang)) : AList BlockId Nat :=
  (indexed blocks).map fun (idx, blk) => (blk.id, offset + idx)

/-- Synthetic edge-split block created for same-target parameterized branches. -/
structure SplitEdge {Ty : Type} (lang : LoweringLanguage Ty) where
  predIndex : Nat
  splitIndex : Nat
  targetId : BlockId
  targetIndex : Nat
  arguments : List (Sigma (SSARead Ty lang.literal))

/-- Collect all synthetic split blocks needed for same-target parameterized branches. -/
def collectSplitEdges {Ty : Type} {lang : LoweringLanguage Ty} (offset : Nat)
    (blocks : List (BIRBlock lang)) (indices : AList BlockId Nat) :
    List (SplitEdge lang) :=
  let rec go : List (Nat × BIRBlock lang) → Nat → List (SplitEdge lang) → List (SplitEdge lang)
    | [], _, revAcc => revAcc.reverse
    | (j, blk) :: rest, nextIdx, revAcc =>
      match blk.ending with
      | .branch _ yes no =>
        if yes.target == no.target && targetHasParams blocks yes.target then
          match AList.lookup indices yes.target with
          | some tgtIdx =>
            go rest (nextIdx + 1) (⟨offset + j, nextIdx, yes.target, tgtIdx, no.arguments⟩ :: revAcc)
          | none => go rest nextIdx revAcc
        else
          go rest nextIdx revAcc
      | _ => go rest nextIdx revAcc
  go (indexed blocks) (offset + blocks.length) []

/-- Normalize one `BIRTerm` to a dense-indexed `NormTerm`. -/
def normalizeTerm {Ty : Type} {lang : LoweringLanguage Ty}
    (indices : AList BlockId Nat) (splits : List (SplitEdge lang)) (predIdx : Nat)
    (ending : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    Except StageFailure (NormTerm lang) :=
  match ending with
  | .ret v => .ok (.ret v)
  | .trap slot => .ok (.trap slot)
  | .jump edge =>
    match AList.lookup indices edge.target with
    | some tgtIdx => .ok (.jump tgtIdx edge.arguments)
    | none => .error (.invalidInput invalidInputRule)
  | .branch test yes no =>
    match AList.lookup indices yes.target, AList.lookup indices no.target with
    | some yesIdx, some rawNoIdx =>
      match splits.find? (·.predIndex == predIdx) with
      | some sp => .ok (.branch test yesIdx yes.arguments sp.splitIndex [])
      | none => .ok (.branch test yesIdx yes.arguments rawNoIdx no.arguments)
    | _, _ => .error (.invalidInput invalidInputRule)

/-- Normalize one reachable `(j, blk)` into a `NormBlock`. -/
def normalizeBlock {Ty : Type} {lang : LoweringLanguage Ty} (offset : Nat)
    (indices : AList BlockId Nat) (splits : List (SplitEdge lang))
    (pair : Nat × BIRBlock lang) : Except StageFailure (NormBlock lang) := do
  let term ← normalizeTerm indices splits (offset + pair.1) pair.2.ending
  return { sourceId := some pair.2.id, params := pair.2.params, body := pair.2.body, term := term }

/-- Normalize a `BIRGraph` into a `NormGraph` satisfying LCB's CFG structural invariants. -/
def normalizeGraph {Ty : Type} {lang : LoweringLanguage Ty} (graph : BIRGraph lang) :
    Except StageFailure (NormGraph lang) := do
  let some blocks := orderedReachableBlocks graph
    | throw (.invalidInput invalidInputRule)
  let paramCount := match blocks with
    | entryBlk :: _ => entryBlk.params.length
    | [] => 0
  let entryHasPreds := hasIncomingEdge blocks graph.entry
  let offset := if entryHasPreds then 1 else 0
  let indices := blockIndexTable offset blocks
  let splits := collectSplitEdges offset blocks indices
  let realBlocks ← (indexed blocks).mapM (normalizeBlock offset indices splits)
  let splitBlocks : List (NormBlock lang) := splits.map fun sp =>
    { sourceId := none, params := [], body := [], term := .jump sp.targetIndex sp.arguments }
  let trampoline : List (NormBlock lang) :=
    if entryHasPreds then
      [{ sourceId := none, params := [], body := [], term := .jumpEntryParams 1 paramCount }]
    else []
  return { paramCount, entryHasPreds, blocks := trampoline ++ realBlocks ++ splitBlocks }

/-! ## Canonical LCB value numbering -/

/-- Number of LCB `Source.Instruction`s emitted for one `SSAInst`. -/
def instWidth {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → Nat
  | .located _ (@SSAInst.op _ _ .read ..) => 1
  | .located _ (@SSAInst.op _ _ (.arithmetic _) ..) => 4
  | .located _ (.addWithOverflow ..) => 6
  | _ => 0

/-- Register definitions `(regId, offset)` introduced by one `SSAInst`. -/
def instDefs {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → List (Nat × Nat)
  | .located _ (@SSAInst.op _ _ .read _ _ (.reg dst) ..) => [(dst.id, 0)]
  | .located _ (@SSAInst.op _ _ (.arithmetic _) _ _ (.reg dst) ..) => [(dst.id, 3)]
  | .located _ (.addWithOverflow _ (.reg dst) (.reg flag) ..) => [(dst.id, 3), (flag.id, 5)]
  | _ => []

/-- Intermediate (unnamed) value offsets introduced by one `SSAInst`. -/
def instInterOffsets {Ty : Type} {lang : LoweringLanguage Ty} : SSAOp lang → List Nat
  | .located _ (@SSAInst.op _ _ .read ..) => []
  | .located _ (@SSAInst.op _ _ (.arithmetic _) ..) => [0, 1, 2]
  | .located _ (.addWithOverflow ..) => [0, 1, 2, 4]
  | _ => []

/-- Number of `Source.Phi` nodes emitted in block `j` (block `0` never has phis). -/
def blockPhiCount {Ty : Type} {lang : LoweringLanguage Ty} (j : Nat) (blk : NormBlock lang) : Nat :=
  if j == 0 then 0 else blk.params.length

/-- Number of LCB values defined by block `j`. -/
def blockSize {Ty : Type} {lang : LoweringLanguage Ty} (j : Nat) (blk : NormBlock lang) : Nat :=
  blockPhiCount j blk + (blk.body.map fun op => instWidth op).sum

/-- First LCB value id defined in block `j`. -/
def blockBase {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) (j : Nat) : Nat :=
  norm.paramCount + (((indexed norm.blocks).take j).map fun (idx, blk) => blockSize idx blk).sum

/-- Offset of instruction `i`'s first value within block `j`. -/
def instBase {Ty : Type} {lang : LoweringLanguage Ty} (j : Nat) (blk : NormBlock lang) (i : Nat) :
    Nat :=
  blockPhiCount j blk + ((blk.body.take i).map fun op => instWidth op).sum

/-- Total number of LCB values in `norm` (parameters plus all block phis and instructions). -/
def valueCount {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : Nat :=
  norm.paramCount + ((indexed norm.blocks).map fun (idx, blk) => blockSize idx blk).sum

/-- Association list mapping every BIR register id defined in `norm` to its LCB `Source.ValueId`. -/
def regIds {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : AList Nat Nat :=
  (indexed norm.blocks).flatMap fun (j, blk) =>
    let paramIds := (indexed blk.params).map fun (k, ⟨_, reg⟩) =>
      (reg.id, if j == 0 then k else blockBase norm j + k)
    let bodyIds := (indexed blk.body).flatMap fun (i, op) =>
      (instDefs op).map fun (r, off) => (r, blockBase norm j + instBase j blk i + off)
    paramIds ++ bodyIds

/-- All intermediate (non-register) LCB value ids in `norm`. -/
def intermediates {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : List Nat :=
  (indexed norm.blocks).flatMap fun (j, blk) =>
    (indexed blk.body).flatMap fun (i, op) =>
      (instInterOffsets op).map fun off => blockBase norm j + instBase j blk i + off

/-- Look up the LCB `Source.ValueId` assigned to BIR register `r`. -/
def regId {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) (r : Nat) :
    Option Source.ValueId :=
  AList.lookup (regIds norm) r

/-- Executable numbering invariant check for simulation/validation consumers. -/
def numberingOk {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang) : Bool :=
  let ids := regIds norm
  let slots := List.map Prod.snd ids
  decide (List.map Prod.fst ids).Nodup && decide slots.Nodup &&
    slots.all (· < valueCount norm) && (intermediates norm).all (· < valueCount norm) &&
    (intermediates norm).all fun m => !slots.contains m

/-! ## Operand, phi, instruction, terminator, and function lowering -/

/-- Lower a typed `SSARead` to an LCB `Source.Operand`. -/
def emitRead (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) {ty : language.operands.Ty} :
    SSARead language.operands.Ty lang.literal ty → Except StageFailure Source.Operand
  | .value v =>
    match regId norm v.id with
    | some id => .ok (.local id)
    | none => .error (.invalidInput invalidInputRule)
  | .literal lit =>
    match decodeLiteralWord language lit with
    | some val => .ok (.literal val)
    | none => .error (.invalidInput invalidInputRule)

/-- Incoming phi operand choice from a single predecessor edge into target block `targetIdx`. -/
inductive PhiEdgeArg {Ty : Type} (lang : LoweringLanguage Ty) where
  | reads (args : List (Sigma (SSARead Ty lang.literal)))
  | entryParam (count : Nat)

/-- Incoming edges targeting `targetIdx` from block `predIdx`. -/
def edgesTo {Ty : Type} {lang : LoweringLanguage Ty} (targetIdx predIdx : Nat) :
    NormTerm lang → List (Nat × PhiEdgeArg lang)
  | .jump t args => if t == targetIdx then [(predIdx, .reads args)] else []
  | .jumpEntryParams t count => if t == targetIdx then [(predIdx, .entryParam count)] else []
  | .branch _ y yArgs n nArgs =>
    (if y == targetIdx then [(predIdx, .reads yArgs)] else []) ++
    (if n == targetIdx then [(predIdx, .reads nArgs)] else [])
  | .ret _ | .trap _ => []

/-- All incoming edges into block `targetIdx`, in strictly increasing predecessor index order. -/
def incomingEdges {Ty : Type} {lang : LoweringLanguage Ty} (norm : NormGraph lang)
    (targetIdx : Nat) : List (Nat × PhiEdgeArg lang) :=
  (indexed norm.blocks).flatMap fun (predIdx, blk) => edgesTo targetIdx predIdx blk.term

/-- Emit the `k`-th `Source.Phi` of block `j` (`j > 0`). -/
def emitPhi (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) (j k : Nat) : Except StageFailure Source.Phi := do
  let arms ← (incomingEdges norm j).mapM fun (predIdx, edgeArg) => do
    let opnd ← match edgeArg with
      | .entryParam count =>
        if k < count then .ok (.local k) else .error (.invalidInput invalidInputRule)
      | .reads args =>
        match args[k]? with
        | some ⟨_, read⟩ => emitRead language norm read
        | none => .error (.invalidInput invalidInputRule)
    return (predIdx, opnd)
  return { destination := blockBase norm j + k, width := .word, incoming := arms.toArray }

/-- Emit the LCB `Source.Instruction` expansion of one `SSAInst` starting at value id `base`. -/
def emitInst (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) (base : Nat) (inst : SSAOp lang) :
    Except StageFailure (List Source.Instruction) :=
  match inst with
  | .located _ (@SSAInst.op _ _ opcode _ ty (.reg _) _ args checks addresses) =>
    if !addresses.isEmpty || !(checks.all (·.disposition != .residual)) then
      .error (.invalidInput invalidInputRule)
    else match opcode with
      | .read =>
        match args with
        | .cons arg rest =>
          match rest with
          | .nil => do
            let arg' ← emitRead language norm arg
            return [wordIns base (.copy arg')]
          | .cons _ _ => .error (.invalidInput invalidInputRule)
        | .nil => .error (.invalidInput invalidInputRule)
      | .arithmetic mOp =>
        match wrapOpOfMachineOp mOp with
        | none => .error (.invalidInput invalidInputRule)
        | some wOp =>
          match language.scalarType ty with
          | some (.int t) =>
            if !inWordProfile t then
              .error (.invalidInput invalidInputRule)
            else match args with
              | .cons lhs r1 =>
                match r1 with
                | .cons rhs r2 =>
                  match r2 with
                  | .nil => do
                    let lhs' ← emitRead language norm lhs
                    let rhs' ← emitRead language norm rhs
                    return wrapExpansion wOp t base lhs' rhs'
                  | .cons _ _ => .error (.invalidInput invalidInputRule)
                | .nil => .error (.invalidInput invalidInputRule)
              | .nil => .error (.invalidInput invalidInputRule)
          | _ => .error (.invalidInput invalidInputRule)
      | .named _ => .error (.invalidInput invalidInputRule)
  | .located _ (.addWithOverflow t (.reg _) (.reg _) lhs rhs) =>
    if !inWordProfile t then
      .error (.invalidInput invalidInputRule)
    else do
      let lhs' ← emitRead language norm lhs
      let rhs' ← emitRead language norm rhs
      return checkedOpExpansion .add t base lhs' rhs'
  | _ =>
    .error (.invalidInput invalidInputRule)

/-- Emit the LCB `Source.Terminator` for a normalized block terminator. -/
def emitTerm (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) : NormTerm lang → Except StageFailure Source.Terminator
  | .ret none => .ok (.ret (.literal (exitWord 0)))
  | .ret (some ⟨_, arg⟩) => do
    let arg' ← emitRead language norm arg
    return .ret arg'
  | .trap slot => .ok (.ret (.literal (trapWord slot.index)))
  | .jump tgt _ => .ok (.jump tgt)
  | .jumpEntryParams tgt _ => .ok (.jump tgt)
  | .branch test yes _ no _ => do
    let test' ← emitRead language norm test
    return .branch test' yes no

/-- Emit one LCB `Source.Block` from normalized block `(j, blk)`. -/
def emitBlock (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (norm : NormGraph lang) (pair : Nat × NormBlock lang) :
    Except StageFailure Source.Block := do
  let j := pair.1
  let blk := pair.2
  let phis ← if j == 0 then Except.ok [] else (indexed blk.params).mapM fun p => emitPhi language norm j p.1
  let insts ← (indexed blk.body).mapM fun p =>
    emitInst language norm (blockBase norm j + instBase j blk p.1) p.2
  let term ← emitTerm language norm blk.term
  return { phis := phis.toArray, instructions := insts.flatten.toArray, terminator := term }

/-- Lower a `BIRGraph` into an LCB `Source.Function` (prior to `validateJob`). -/
def adaptGraph (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (graph : BIRGraph lang) : Except StageFailure Source.Function := do
  let norm ← normalizeGraph graph
  let blocks ← (indexed norm.blocks).mapM (emitBlock language norm)
  return { resultWidth := .word
           parameters := Array.replicate norm.paramCount .word
           valueWidths := Array.replicate (valueCount norm) .word
           blocks := blocks.toArray }

end Final


section LegacyAdapter

variable {Ty : Type} {lang : LoweringLanguage Ty}

private theorem legacy_successor_targets
    (term : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    (BIR.legacyTerm term).successors.map CFGEdge.target = term.successors.map CFGEdge.target := by
  cases term <;> rfl

private theorem legacy_reachable (graph : BIRGraph lang) :
    LegacyBIR.reachableBlocks (BIR.toLegacyGraph graph) = BIR.reachableBlocks graph := by
  simp only [LegacyBIR.reachableBlocks, BIR.reachableBlocks, BIR.toLegacyGraph, Array.toList_map,
    List.map_map, List.flatMap_map]
  congr 1
  apply congrArg List.flatten
  apply List.map_congr_left
  intro block _
  simp only [BIR.toLegacyBlock]
  have h := congrArg (List.map (block.id, ·)) (legacy_successor_targets block.ending)
  simpa only [List.map_map, Function.comp_def] using h

private theorem legacy_ordered (graph : BIRGraph lang) :
    orderedReachableBlocks (BIR.toLegacyGraph graph) =
      (Final.orderedReachableBlocks graph).map (List.map BIR.toLegacyBlock) := by
  unfold orderedReachableBlocks Final.orderedReachableBlocks
  rw [legacy_reachable]
  simp only [BIR.toLegacyGraph, Array.toList_map, List.find?_map, Function.comp_def, BIR.toLegacyBlock]
  rw [List.filter_map]
  cases graph.blocks.toList.find? (·.id == graph.entry) <;> rfl

private theorem legacy_incoming (blocks : List (Final.BIRBlock lang)) (target : BlockId) :
    hasIncomingEdge (blocks.map BIR.toLegacyBlock) target = Final.hasIncomingEdge blocks target := by
  simp only [hasIncomingEdge, Final.hasIncomingEdge, List.any_map, Function.comp_def]
  congr 1
  funext block
  change ((BIR.legacyTerm block.ending).successors.any _) = _
  cases block.ending <;> rfl

private theorem legacy_target_params (blocks : List (Final.BIRBlock lang)) (target : BlockId) :
    targetHasParams (blocks.map BIR.toLegacyBlock) target = Final.targetHasParams blocks target := by
  simp only [targetHasParams, Final.targetHasParams, List.find?_map, Function.comp_def, BIR.toLegacyBlock]
  cases blocks.find? (·.id == target) <;> simp [BIR.toLegacyBlock]

private theorem legacy_indexedFrom_map {A B : Type} (f : A → B) (xs : List A) (n : Nat) :
    Runtime.indexedFrom n (xs.map f) = (Runtime.indexedFrom n xs).map (fun x => (x.1, f x.2)) := by
  induction xs generalizing n with
  | nil => rfl
  | cons x xs ih => simp only [List.map_cons, Runtime.indexedFrom, ih]

private theorem legacy_indices (blocks : List (Final.BIRBlock lang)) (offset : Nat) :
    blockIndexTable offset (blocks.map BIR.toLegacyBlock) = Final.blockIndexTable offset blocks := by
  simp only [blockIndexTable, Final.blockIndexTable, indexed, legacy_indexedFrom_map, List.map_map]
  rfl

private def legacySplit (sp : Final.SplitEdge lang) : SplitEdge lang :=
  ⟨sp.predIndex, sp.splitIndex, sp.targetId, sp.targetIndex, sp.arguments.map BIR.legacyOperand⟩

private theorem legacy_splits (blocks : List (Final.BIRBlock lang)) (indices : AList BlockId Nat)
    (offset : Nat) :
    collectSplitEdges offset (blocks.map BIR.toLegacyBlock) indices =
      (Final.collectSplitEdges offset blocks indices).map legacySplit := by
  unfold collectSplitEdges Final.collectSplitEdges
  simp only [indexed, legacy_indexedFrom_map, List.length_map]
  generalize Runtime.indexedFrom 0 blocks = entries
  generalize offset + blocks.length = next
  suffices same : ∀ (xs : List (Nat × Final.BIRBlock lang)) n acc,
      collectSplitEdges.go offset (blocks.map BIR.toLegacyBlock) indices
        (xs.map fun x => (x.1, BIR.toLegacyBlock x.2)) n (acc.map legacySplit) =
      (Final.collectSplitEdges.go offset blocks indices xs n acc).map legacySplit by
    exact same entries next []
  intro xs n acc
  induction xs generalizing n acc with
  | nil => simp [collectSplitEdges.go, Final.collectSplitEdges.go, List.map_reverse]
  | cons x xs ih =>
    obtain ⟨j, block⟩ := x
    cases ending : block.ending <;>
      simp only [List.map_cons, collectSplitEdges.go, Final.collectSplitEdges.go, BIR.toLegacyBlock,
        ending, BIR.legacyTerm, legacy_target_params]
    all_goals try solve | exact ih _ _
    rename_i test yes no
    by_cases h : (yes.target == no.target && Final.targetHasParams blocks yes.target) = true
    · simp only [h, ite_true]
      cases AList.lookup indices yes.target with
      | none => exact ih n acc
      | some target => exact ih (n + 1) (⟨offset + j, n, yes.target, target, no.arguments⟩ :: acc)
    · simp only [h]
      exact ih n acc

private def legacyNormTerm : Final.NormTerm lang → NormTerm lang
  | .ret value => .ret (value.map BIR.legacyOperand)
  | .trap slot => .trap slot
  | .jump target args => .jump target (args.map BIR.legacyOperand)
  | .jumpEntryParams target count => .jumpEntryParams target count
  | .branch test yes ya no na => .branch (BIR.legacyRead test) yes (ya.map BIR.legacyOperand)
      no (na.map BIR.legacyOperand)

private def legacyNormBlock (block : Final.NormBlock lang) : NormBlock lang :=
  ⟨block.sourceId, block.params.map fun p => ⟨p.1, ⟨p.2.id⟩⟩,
    block.body.filterMap BIR.legacyOp, legacyNormTerm block.term⟩

private def legacyNorm (norm : Final.NormGraph lang) : NormGraph lang :=
  ⟨norm.paramCount, norm.entryHasPreds, norm.blocks.map legacyNormBlock⟩

private theorem legacy_normalize_term (indices : AList BlockId Nat) (splits : List (Final.SplitEdge lang))
    (predIdx : Nat) (term : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    normalizeTerm indices (splits.map legacySplit) predIdx (BIR.legacyTerm term) =
      (Final.normalizeTerm indices splits predIdx term).map legacyNormTerm := by
  cases term with
  | jump edge =>
    simp only [BIR.legacyTerm, normalizeTerm, Final.normalizeTerm]
    cases AList.lookup indices edge.target <;> rfl
  | branch test yes no =>
    simp only [BIR.legacyTerm, normalizeTerm, Final.normalizeTerm, List.find?_map, Function.comp_def,
      legacySplit]
    cases AList.lookup indices yes.target <;> cases AList.lookup indices no.target <;> try rfl
    cases splits.find? (·.predIndex == predIdx) <;> rfl
  | _ => rfl

private theorem legacy_normalize_blocks (offset : Nat) (indices : AList BlockId Nat)
    (splits : List (Final.SplitEdge lang)) (pairs : List (Nat × Final.BIRBlock lang)) :
    (pairs.map fun (j, b) => (j, BIR.toLegacyBlock b)).mapM (normalizeBlock offset indices (splits.map legacySplit)) =
      (pairs.mapM (Final.normalizeBlock offset indices splits)).map (List.map legacyNormBlock) := by
  induction pairs with
  | nil => rfl
  | cons pair pairs ih =>
    obtain ⟨j, b⟩ := pair
    simp only [List.map_cons, List.mapM_cons, normalizeBlock, Final.normalizeBlock, BIR.toLegacyBlock,
      legacy_normalize_term]
    erw [ih]
    cases Final.normalizeTerm indices splits (offset + j) b.ending <;> try rfl
    cases pairs.mapM (Final.normalizeBlock offset indices splits) <;> rfl

private theorem legacy_normalize (graph : BIRGraph lang) :
    normalizeGraph (BIR.toLegacyGraph graph) = (Final.normalizeGraph graph).map legacyNorm := by
  unfold normalizeGraph Final.normalizeGraph
  rw [legacy_ordered]
  cases Final.orderedReachableBlocks graph with
  | none => rfl
  | some blocks =>
    simp only [Option.map_some, BIR.toLegacyGraph, legacy_incoming, legacy_indices, legacy_splits,
      bind, Except.bind, indexed, legacy_indexedFrom_map, legacy_normalize_blocks]
    let preds := Final.hasIncomingEdge blocks graph.entry
    let offset := if preds then 1 else 0
    let indices := Final.blockIndexTable offset blocks
    let splits := Final.collectSplitEdges offset blocks indices
    have hSplit :
        List.map (fun sp : SplitEdge lang =>
          (⟨none, [], [], .jump sp.targetIndex sp.arguments⟩ : NormBlock lang)) (splits.map legacySplit) =
        (splits.map fun sp => (⟨none, [], [], .jump sp.targetIndex sp.arguments⟩ :
          Final.NormBlock lang)).map legacyNormBlock := by
      simp only [List.map_map]
      rfl
    cases (Runtime.indexedFrom 0 blocks).mapM (Final.normalizeBlock offset indices splits) with
    | error err =>
      rfl
    | ok normalized =>
      simp only [Except.map, pure, Except.pure, legacyNorm, List.map_append]
      have same := hSplit
      dsimp only [splits, indices, offset, preds] at same
      rw [same]
      cases blocks <;> simp only [List.map_cons, List.map_nil, BIR.toLegacyBlock, List.length_map] <;>
        split <;> simp [*, legacyNormBlock, legacyNormTerm]


private def legacyInstruction (op : SSAOp lang) : LegacySSAInst lang :=
  ((BIR.legacyOp op).map LocatedOp.instruction).getD (.beginLifetime ⟨0⟩)

private theorem legacy_all_instructions (body : List (SSAOp lang))
    (ready : ∀ op ∈ body, op.collapseStorageForms = []) :
    (body.filterMap BIR.legacyOp).map LocatedOp.instruction = body.map legacyInstruction := by
  induction body with
  | nil => rfl
  | cons op body ih =>
    have opReady := ready op List.mem_cons_self
    have tail := ih fun op ho => ready op (List.mem_cons_of_mem _ ho)
    have present : (BIR.legacyOp op).isSome = true := by
      obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms opReady
      cases inst with
      | op dst =>
        have h := regs ⟨_, dst⟩ List.mem_cons_self
        cases dst <;> first | contradiction | rfl
      | addWithOverflow _ dst flag =>
        have h₁ := regs ⟨_, dst⟩ List.mem_cons_self
        have h₂ := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
        cases dst <;> cases flag <;> first | contradiction | rfl
      | call _ dst =>
        rcases dst with _ | ⟨ty, dst⟩
        · rfl
        · have h := regs ⟨ty, dst⟩ List.mem_cons_self
          cases dst <;> first | contradiction | rfl
      | destructure src fields =>
        have conv : ∃ out : List (FieldId × Sigma (LegacySSAValue Ty)),
            (fields.mapM fun x => do
              let v ← BIR.legacyDest x.2.2
              return (x.1, (⟨x.2.1, v⟩ : Sigma (LegacySSAValue Ty)))) = some out := by
          change ∀ dst ∈ fields.map Prod.snd, dst.2.isRegister = true at regs
          clear ready opReady tail
          induction fields with
          | nil => exact ⟨[], rfl⟩
          | cons x xs ih =>
            obtain ⟨out, conv⟩ := ih (fun dst found => regs dst (List.mem_cons_of_mem _ found))
            obtain ⟨field, ty, dst⟩ := x
            have h := regs ⟨ty, dst⟩ (by simp)
            cases dst with
            | place => cases h
            | reg dst =>
              refine ⟨(field, ⟨ty, ⟨dst.id⟩⟩) :: out, ?_⟩
              rw [List.mapM_cons, conv]
              rfl
        obtain ⟨out, conv⟩ := conv
        simp only [BIR.legacyOp]
        erw [conv]
        rfl
      | _ => rfl
    cases converted : BIR.legacyOp op with
    | none => simp [converted] at present
    | some old => simp only [List.filterMap_cons, converted, List.map_cons, legacyInstruction,
        Option.map_some, Option.getD_some, tail]

private theorem legacy_instWidth (op : SSAOp lang) (ready : op.collapseStorageForms = []) :
    instWidth (legacyInstruction op) = Final.instWidth op := by
  obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  cases inst with
  | @op opcode _ _ dst _ _ _ _ =>
    have h := regs ⟨_, dst⟩ List.mem_cons_self
    cases dst with
    | place => cases h
    | reg => cases opcode <;> rfl
  | addWithOverflow _ dst flag =>
    have h₁ := regs ⟨_, dst⟩ List.mem_cons_self
    have h₂ := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> first | contradiction | rfl
  | call _ dst =>
    rcases dst with _ | ⟨ty, dst⟩
    · rfl
    · cases dst <;> rfl
  | destructure =>
    simp only [legacyInstruction, BIR.legacyOp, bind, Option.bind]
    split <;> rfl
  | _ => rfl

private theorem legacy_instDefs (op : SSAOp lang) (ready : op.collapseStorageForms = []) :
    instDefs (legacyInstruction op) = Final.instDefs op := by
  obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  cases inst with
  | @op opcode _ _ dst _ _ _ _ =>
    have h := regs ⟨_, dst⟩ List.mem_cons_self
    cases dst with
    | place => cases h
    | reg => cases opcode <;> rfl
  | addWithOverflow _ dst flag =>
    have h₁ := regs ⟨_, dst⟩ List.mem_cons_self
    have h₂ := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> first | contradiction | rfl
  | call _ dst =>
    rcases dst with _ | ⟨ty, dst⟩
    · rfl
    · cases dst <;> rfl
  | destructure =>
    simp only [legacyInstruction, BIR.legacyOp, bind, Option.bind]
    split <;> rfl
  | _ => rfl

private def BodyReady (body : List (SSAOp lang)) : Prop :=
  ∀ op ∈ body, op.collapseStorageForms = []

private def NormReady (norm : Final.NormGraph lang) : Prop :=
  ∀ block ∈ norm.blocks, BodyReady block.body

private theorem legacy_taken_widths (body : List (SSAOp lang)) (ready : BodyReady body) (n : Nat) :
    (((body.filterMap BIR.legacyOp).take n).map fun op => instWidth op.instruction) =
      ((body.take n).map Final.instWidth) := by
  have conv := congrArg (List.take n) (legacy_all_instructions body ready)
  simp only [← List.map_take] at conv
  have h := congrArg (List.map instWidth) conv
  simp only [List.map_map, Function.comp_def] at h
  rw [h]
  exact List.map_congr_left fun op mem => legacy_instWidth op (ready op (List.mem_of_mem_take mem))

private theorem legacy_widths (body : List (SSAOp lang)) (ready : BodyReady body) :
    ((body.filterMap BIR.legacyOp).map fun op => instWidth op.instruction) = body.map Final.instWidth := by
  have h := congrArg (List.map instWidth) (legacy_all_instructions body ready)
  simp only [List.map_map, Function.comp_def] at h
  rw [h]
  exact List.map_congr_left fun op mem => legacy_instWidth op (ready op mem)

private theorem legacy_blockSize (j : Nat) (b : Final.NormBlock lang) (ready : BodyReady b.body) :
    blockSize j (legacyNormBlock b) = Final.blockSize j b := by
  simp only [blockSize, Final.blockSize, blockPhiCount, Final.blockPhiCount, legacyNormBlock,
    List.length_map, legacy_widths _ ready]

private theorem legacy_instBase (j i : Nat) (b : Final.NormBlock lang) (ready : BodyReady b.body) :
    instBase j (legacyNormBlock b) i = Final.instBase j b i := by
  simp only [instBase, Final.instBase, blockPhiCount, Final.blockPhiCount, legacyNormBlock,
    List.length_map, legacy_taken_widths _ ready]

private theorem legacy_indexed_mem {A : Type} {xs : List A} {j : Nat} {x : A}
    (mem : (j, x) ∈ indexed xs) : x ∈ xs := by
  have aux : ∀ (xs : List A) n, (j, x) ∈ Runtime.indexedFrom n xs → x ∈ xs := by
    intro xs n
    induction xs generalizing n with
    | nil => intro h; cases h
    | cons a xs ih =>
      intro mem
      rcases List.mem_cons.mp mem with h | h
      · exact List.mem_cons.mpr (.inl (congrArg Prod.snd h))
      · exact List.mem_cons_of_mem _ (ih _ h)
  exact aux xs 0 mem

private theorem legacy_blockBase (norm : Final.NormGraph lang) (ready : NormReady norm) (n : Nat) :
    blockBase (legacyNorm norm) n = Final.blockBase norm n := by
  simp only [blockBase, Final.blockBase, legacyNorm, indexed, legacy_indexedFrom_map, ← List.map_take, List.map_map]
  congr 2
  apply List.map_congr_left
  rintro ⟨j, b⟩ found
  exact legacy_blockSize j b (ready b (legacy_indexed_mem (List.mem_of_mem_take found)))

private theorem legacy_valueCount (norm : Final.NormGraph lang) (ready : NormReady norm) :
    valueCount (legacyNorm norm) = Final.valueCount norm := by
  simp only [valueCount, Final.valueCount, legacyNorm, indexed, legacy_indexedFrom_map, List.map_map]
  congr 2
  apply List.map_congr_left
  rintro ⟨j, b⟩ found
  exact legacy_blockSize j b (ready b (legacy_indexed_mem found))

private theorem legacy_ordered_mem {graph : BIRGraph lang} {blocks : List (Final.BIRBlock lang)}
    (ordered : Final.orderedReachableBlocks graph = some blocks) :
    ∀ block ∈ blocks, block ∈ graph.blocks.toList := by
  unfold Final.orderedReachableBlocks at ordered
  cases found : graph.blocks.toList.find? (·.id == graph.entry) <;>
    simp only [found, Option.some.injEq, reduceCtorEq] at ordered
  subst blocks
  intro b hb
  rcases List.mem_cons.mp hb with rfl | hb
  · exact List.mem_of_find?_eq_some found
  · exact (List.mem_filter.mp hb).1

private theorem normalized_origin {A B : Type} (f : A → Except StageFailure B)
    {xs : List A} {ys : List B} (converted : xs.mapM f = .ok ys) :
    ∀ y ∈ ys, ∃ x ∈ xs, f x = .ok y := by
  induction xs generalizing ys with
  | nil =>
    cases Except.ok.inj converted
    intro y h
    cases h
  | cons x xs ih =>
    rw [List.mapM_cons] at converted
    cases head : f x with
    | error => simp [head, bind, Except.bind] at converted
    | ok first =>
      cases tail : xs.mapM f with
      | error => simp [head, tail, bind, Except.bind] at converted
      | ok rest =>
        simp only [head, tail, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at converted
        subst ys
        intro y mem
        rcases List.mem_cons.mp mem with rfl | mem
        · exact ⟨x, List.mem_cons_self, head⟩
        · obtain ⟨a, ha, eq⟩ := ih tail _ mem
          exact ⟨a, List.mem_cons_of_mem _ ha, eq⟩

private theorem final_normalized_body_origin {graph : BIRGraph lang} {norm : Final.NormGraph lang}
    (normalized : Final.normalizeGraph graph = .ok norm) (b : Final.NormBlock lang) (hb : b ∈ norm.blocks) :
    b.body = [] ∨ ∃ block ∈ graph.blocks.toList, b.body = block.body := by
  unfold Final.normalizeGraph at normalized
  cases found : Final.orderedReachableBlocks graph with
  | none => simp [found] at normalized
  | some blocks =>
    simp only [found] at normalized
    let preds := Final.hasIncomingEdge blocks graph.entry
    let offset := if preds then 1 else 0
    let indices := Final.blockIndexTable offset blocks
    let splits := Final.collectSplitEdges offset blocks indices
    cases rebuilt : (indexed blocks).mapM (Final.normalizeBlock offset indices splits) with
    | error err =>
      simp [preds, offset, indices, splits, rebuilt, bind, Except.bind] at normalized
    | ok rebuiltBlocks =>
      simp [preds, offset, indices, splits, rebuilt, bind, Except.bind, pure, Except.pure] at normalized
      subst norm
      rw [List.mem_append, List.mem_append] at hb
      rcases hb with h | h | h
      · left
        by_cases preds : Final.hasIncomingEdge blocks graph.entry = true
        · simp only [preds, ite_true] at h
          obtain rfl := List.mem_singleton.mp h
          rfl
        · simp [preds] at h
      · obtain ⟨⟨j, block⟩, mem, emitted⟩ := normalized_origin _ rebuilt b h
        right
        refine ⟨block, legacy_ordered_mem found _ (legacy_indexed_mem mem), ?_⟩
        unfold Final.normalizeBlock at emitted
        cases term : Final.normalizeTerm indices splits (offset + j) block.ending with
        | error => simp [term, bind, Except.bind] at emitted
        | ok _ =>
          simp only [term, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at emitted
          cases emitted
          rfl
      · left
        obtain ⟨_, _, rfl⟩ := List.mem_map.mp h
        rfl


private theorem legacy_indexed_instructions (body : List (SSAOp lang)) (ready : BodyReady body) :
    (indexed (body.filterMap BIR.legacyOp)).map (fun p => (p.1, p.2.instruction)) =
      (indexed body).map (fun p => (p.1, legacyInstruction p.2)) := by
  have h := congrArg indexed (legacy_all_instructions body ready)
  simpa only [indexed, legacy_indexedFrom_map] using h

private theorem legacy_regIds (norm : Final.NormGraph lang) (ready : NormReady norm) :
    regIds (legacyNorm norm) = Final.regIds norm := by
  simp only [regIds, Final.regIds, legacyNorm, indexed, legacy_indexedFrom_map, List.flatMap_map]
  apply congrArg List.flatten
  apply List.map_congr_left
  rintro ⟨j, block⟩ hb
  have good := ready block (legacy_indexed_mem hb)
  change
    ((indexed (legacyNormBlock block).params).map (fun (k, ⟨_, reg⟩) =>
      (reg.id, if j == 0 then k else blockBase (legacyNorm norm) j + k))) ++
    (indexed (legacyNormBlock block).body).flatMap (fun (i, op) =>
      (instDefs op.instruction).map fun (r, off) =>
        (r, blockBase (legacyNorm norm) j + instBase j (legacyNormBlock block) i + off)) =
    ((indexed block.params).map (fun (k, ⟨_, reg⟩) =>
      (reg.id, if j == 0 then k else Final.blockBase norm j + k))) ++
    (indexed block.body).flatMap (fun (i, op) =>
      (Final.instDefs op).map fun (r, off) =>
        (r, Final.blockBase norm j + Final.instBase j block i + off))
  simp only [legacy_blockBase norm ready, legacy_instBase j _ block good]
  congr 1
  · simp only [legacyNormBlock, indexed, legacy_indexedFrom_map, List.map_map]
    rfl
  · have instrs := legacy_indexed_instructions block.body good
    calc
      _ = ((indexed (block.body.filterMap BIR.legacyOp)).map (fun p => (p.1, p.2.instruction))).flatMap
          (fun (i, op) => (instDefs op).map fun (r, off) =>
            (r, Final.blockBase norm j + Final.instBase j block i + off)) := by
          simp only [List.flatMap_map]
          rfl
      _ = _ := by
        rw [instrs, List.flatMap_map]
        apply congrArg List.flatten
        apply List.map_congr_left
        rintro ⟨i, op⟩ mem
        have h := legacy_instDefs op (good op (legacy_indexed_mem mem))
        simp only [h]

private theorem legacy_emitRead {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
    (norm : Final.NormGraph low) (ready : NormReady norm) {ty} (arg : SSARead _ low.literal ty) :
    emitRead language (legacyNorm norm) (BIR.legacyRead arg) = Final.emitRead language norm arg := by
  cases arg with
  | literal => rfl
  | value =>
    simp only [emitRead, Final.emitRead, BIR.legacyRead, regId, Final.regId, legacy_regIds norm ready]


private def OpClear (op : SSAOp lang) : Prop :=
  match op with
  | .located _ inst => inst.checks.all (·.disposition != .residual) = true
  | .synthetic .. => True

private theorem legacy_emitInst {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
    (norm : Final.NormGraph low) (ready : NormReady norm) (base : Nat) (op : SSAOp low)
    (storage : op.collapseStorageForms = []) (clear : OpClear op) :
    emitInst language (legacyNorm norm) base (legacyInstruction op) = Final.emitInst language norm base op := by
  obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms storage
  cases inst with
  | @op opcode types ty dst f args checks addresses =>
    have reg := regs ⟨_, dst⟩ List.mem_cons_self
    cases dst with
    | place => cases reg
    | reg =>
      change checks.all (·.disposition != .residual) = true at clear
      simp only [legacyInstruction, BIR.legacyOp, BIR.legacyDest, bind, Option.bind, pure,
        Option.map_some, Option.getD_some, emitInst, Final.emitInst, clear, Bool.not_true, Bool.or_false]
      split
      · rfl
      · cases opcode with
        | named => rfl
        | read =>
          cases args with
          | nil => rfl
          | cons a tail =>
            cases tail <;> simp only [BIR.legacyArgs, legacy_emitRead norm ready]
        | arithmetic machine =>
          dsimp only
          cases wrapOpOfMachineOp machine <;> try rfl
          cases language.scalarType ty with
          | none => rfl
          | some value =>
            cases value <;> try rfl
            rename_i t
            by_cases width : (!inWordProfile t) = true
            · simp only [width, ite_true]
            · simp only [width]
              cases args with
              | nil => rfl
              | cons first rest =>
                cases rest with
                | nil => rfl
                | cons second rest =>
                  cases rest <;> simp only [BIR.legacyArgs, legacy_emitRead norm ready]
  | addWithOverflow _ dst flag =>
    have h₁ := regs ⟨_, dst⟩ List.mem_cons_self
    have h₂ := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> try contradiction
    simp only [legacyInstruction, BIR.legacyOp, BIR.legacyDest, bind, Option.bind, pure,
      Option.map_some, Option.getD_some, emitInst, Final.emitInst, legacy_emitRead norm ready]
  | destructure =>
    simp only [legacyInstruction, BIR.legacyOp, bind, Option.bind]
    split <;> rfl
  | call _ dst =>
    rcases dst with _ | ⟨ty, dst⟩
    · rfl
    · cases dst <;> rfl
  | _ => rfl

private theorem legacy_emitTerm {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
    (norm : Final.NormGraph low) (ready : NormReady norm) (term : Final.NormTerm low) :
    emitTerm language (legacyNorm norm) (legacyNormTerm term) = Final.emitTerm language norm term := by
  cases term with
  | ret value =>
    rcases value with _ | ⟨ty, arg⟩
    · rfl
    · simp only [legacyNormTerm, Option.map_some, BIR.legacyOperand, emitTerm, Final.emitTerm,
        legacy_emitRead norm ready]
  | branch =>
    simp only [legacyNormTerm, emitTerm, Final.emitTerm, legacy_emitRead norm ready]
  | _ => rfl

private def legacyPhiArg : Final.PhiEdgeArg lang → PhiEdgeArg lang
  | .entryParam n => .entryParam n
  | .reads args => .reads (args.map BIR.legacyOperand)

private theorem legacy_edgesTo (target j : Nat) (term : Final.NormTerm lang) :
    edgesTo target j (legacyNormTerm term) =
      (Final.edgesTo target j term).map (fun (idx, arg) => (idx, legacyPhiArg arg)) := by
  cases term <;> simp only [legacyNormTerm, edgesTo, Final.edgesTo, List.map_append]
  all_goals repeat' first | rfl | split

private theorem legacy_incoming_edges (norm : Final.NormGraph lang) (target : Nat) :
    incomingEdges (legacyNorm norm) target =
      (Final.incomingEdges norm target).map (fun (idx, arg) => (idx, legacyPhiArg arg)) := by
  simp only [incomingEdges, Final.incomingEdges, legacyNorm, indexed, legacy_indexedFrom_map,
    List.flatMap_map, List.map_flatMap]
  apply congrArg List.flatten
  apply List.map_congr_left
  rintro ⟨idx, b⟩ _
  exact legacy_edgesTo target idx b.term

private theorem legacy_emitPhi {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
    (norm : Final.NormGraph low) (ready : NormReady norm) (j k : Nat) :
    emitPhi language (legacyNorm norm) j k = Final.emitPhi language norm j k := by
  unfold emitPhi Final.emitPhi
  rw [legacy_incoming_edges, legacy_blockBase norm ready, List.mapM_map]
  congr 1
  apply congrArg (fun f => (Final.incomingEdges norm j).mapM f)
  funext edge
  obtain ⟨idx, arg⟩ := edge
  cases arg with
  | entryParam => rfl
  | reads args =>
    simp only [Function.comp_def, legacyPhiArg, List.getElem?_map]
    cases args[k]? with
    | none => rfl
    | some arg =>
      cases arg
      simp only [Option.map_some, BIR.legacyOperand, legacy_emitRead norm ready]


private theorem mapM_agree {A B : Type} (f g : A → Except StageFailure B) (xs : List A)
    (h : ∀ x ∈ xs, f x = g x) : xs.mapM f = xs.mapM g := by
  induction xs with
  | nil => rfl
  | cons a xs ih =>
    rw [List.mapM_cons, List.mapM_cons, h a List.mem_cons_self]
    rw [ih (fun a mem => h a (List.mem_cons_of_mem _ mem))]

private theorem legacy_emitBlock {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
    (norm : Final.NormGraph low) (ready : NormReady norm) (j : Nat) (b : Final.NormBlock low)
    (good : BodyReady b.body) (clear : ∀ op ∈ b.body, OpClear op) :
    emitBlock language (legacyNorm norm) (j, legacyNormBlock b) = Final.emitBlock language norm (j, b) := by
  have phis :
      (indexed (legacyNormBlock b).params).mapM (fun p => emitPhi language (legacyNorm norm) j p.1) =
      (indexed b.params).mapM (fun p => Final.emitPhi language norm j p.1) := by
    simp only [legacyNormBlock, indexed, legacy_indexedFrom_map, List.mapM_map]
    simp only [Function.comp_def, legacy_emitPhi norm ready]
  have insts :
      (indexed (legacyNormBlock b).body).mapM (fun p =>
        emitInst language (legacyNorm norm) (blockBase (legacyNorm norm) j + instBase j (legacyNormBlock b) p.1)
          p.2.instruction) =
      (indexed b.body).mapM (fun p => Final.emitInst language norm
        (Final.blockBase norm j + Final.instBase j b p.1) p.2) := by
    simp only [legacy_blockBase norm ready, legacy_instBase j _ b good]
    let emitLegacy (p : Nat × LegacySSAInst low) :=
      emitInst language (legacyNorm norm) (Final.blockBase norm j + Final.instBase j b p.1) p.2
    calc
      _ = ((indexed (b.body.filterMap BIR.legacyOp)).map (fun p => (p.1, p.2.instruction))).mapM emitLegacy := by
        simp only [List.mapM_map]
        rfl
      _ = _ := by
        rw [legacy_indexed_instructions _ good, List.mapM_map]
        apply mapM_agree
        intro p hp
        have member := legacy_indexed_mem hp
        exact legacy_emitInst norm ready _ _ (good _ member) (clear _ member)
  unfold emitBlock Final.emitBlock
  dsimp only
  rw [phis, insts]
  simp only [legacyNormBlock, legacy_emitTerm norm ready]

/-- On the supported register fragment the final and legacy adapters produce the same LCB function.
The projection keeps trap slots until emission, including their numeric indices. -/
theorem adaptGraph_toLegacy (language : CoreLanguage) {low : LoweringLanguage language.operands.Ty}
    (graph : BIRGraph low)
    (storage : ∀ b ∈ graph.blocks.toList, ∀ op ∈ b.body, op.collapseStorageForms = [])
    (clear : ∀ b ∈ graph.blocks.toList, ∀ op ∈ b.body, OpClear op) :
    Final.adaptGraph language graph = adaptGraph language (BIR.toLegacyGraph graph) := by
  unfold adaptGraph Final.adaptGraph
  rw [legacy_normalize]
  cases h : Final.normalizeGraph graph with
  | error => rfl
  | ok norm =>
    have ready : NormReady norm := by
      intro b hb op ho
      rcases final_normalized_body_origin h b hb with empty | ⟨block, mem, equal⟩
      · rw [empty] at ho
        cases ho
      · exact storage _ mem _ (equal ▸ ho)
    have checks (b : Final.NormBlock low) (hb : b ∈ norm.blocks) : ∀ op ∈ b.body, OpClear op := by
      intro op ho
      rcases final_normalized_body_origin h b hb with empty | ⟨block, mem, equal⟩
      · rw [empty] at ho
        cases ho
      · exact clear _ mem _ (equal ▸ ho)
    have blocks :
        (indexed (legacyNorm norm).blocks).mapM (emitBlock language (legacyNorm norm)) =
          (indexed norm.blocks).mapM (Final.emitBlock language norm) := by
      simp only [legacyNorm, indexed, legacy_indexedFrom_map, List.mapM_map]
      apply mapM_agree
      rintro ⟨j, b⟩ hb
      exact legacy_emitBlock norm ready j b (ready b (legacy_indexed_mem hb)) (checks b (legacy_indexed_mem hb))
    simp only [Except.map, bind, Except.bind]
    rw [blocks, legacy_valueCount norm ready]
    rfl

end LegacyAdapter

/-- Encode a final-carrier BIR after its trap, linking and feature checks. -/
def emitBIRUnvalidated {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) :
    Except StageFailure (LCBInput profile) := do
  if profile.backend != .lcb then
    throw (.unsupportedProfile wrongBackendRule)
  if LCBInput.trapCapacity < bir.sites.size then
    throw (.resource (LCBInput.trapCapacityRefusal bir.sites.size))
  if bir.requiresLCBLinking then
    throw .lcbLinkingUnavailable
  match firstUnsupported (language := language) bir with
  | some cause => throw (.unsupportedFeature profile cause)
  | none =>
    let some diagnostics := bir.sites.toList.mapM (·.diagnosticLine bir.project)
      | throw (.invalidInput invalidInputRule)
    let some (_, graph) := AList.lookup bir.functions bir.entry
      | throw (.invalidInput invalidInputRule)
    let body ← Final.adaptGraph language graph
    return { body
             additionalJobs := additionalJobsFor bir.entry bir.functions
             sites := bir.sites
             runtimeInput := runtimeBytes diagnostics }

/-- Run the backend's job validator on the final carrier's emitted jobs. -/
def emitBIR {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR lang profile) :
    Except StageFailure (LCBInput profile) := do
  let output ← emitBIRUnvalidated (language := language) bir
  (validateJobs output).mapError StageFailure.invalidLCBJob
  return output

/-! ## Pure in-process assembler (zero provisional BIR imports) -/

/-- Typed error returned by the pure in-process LCB assembler. -/
inductive AssembleError where
  | compile (error : CompileError)
  | unsupportedReifyBinary (op : Source.Binary)
  | compatValidate (reason : String)
  | compatEmit (reason : String)
  deriving DecidableEq, Repr

/-- Assemble an LCB `Source.Function` in process for `target`:
* `aarch64Macos` goes through LCB's verified first path (`compileFunction`);
* `x86_64Linux` and `aarch64Linux` validate the job, reify to a single-function module,
  run `validateModule`, and emit through `AMD64`/`AArch64` compatibility backends. -/
def assembleFunction (target : Backend.LCB.Target) (f : Source.Function) :
    Except AssembleError String :=
  match target with
  | .aarch64Macos => do
    let artifact ← (compileFunction (LCBJob.lcbFunctionJob f)).mapError AssembleError.compile
    return ".text\n" ++ artifact.code.fragment ++ ".subsections_via_symbols\n"
  | .x86_64Linux | .aarch64Linux => do
    (validateJob (LCBJob.lcbFunctionJob f)).mapError AssembleError.compile
    let body ← (reify f LCBJob.bodySymbol.name LCBJob.bodySymbol.exported).mapError fun
      | .unsupportedBinary op => .unsupportedReifyBinary op
    let m : LeanCompilerBackend.Module := { functions := #[body] }
    (LeanCompilerBackend.validateModule m).mapError AssembleError.compatValidate
    let emitted := match target with
      | .x86_64Linux => LeanCompilerBackend.AMD64.emitModuleValidated m false false
      | _ => LeanCompilerBackend.AArch64.emitModuleValidated m false false
    emitted.mapError AssembleError.compatEmit

/-- Assemble the body of a produced `LCBInput` in process for its `profile.backendTarget`. -/
def assemble {profile : Profile} (output : LCBInput profile) : Except AssembleError String :=
  assembleFunction profile.backendTarget output.body

/-! ## Constructive structural, refusal, and totality theorems -/

private theorem digitChar_utf8 {d : Nat} (hd : d < 10) :
    [Nat.digitChar d].utf8Encode.data.toList = [UInt8.ofNat (48 + d)] := by
  rcases d with _ | _ | _ | _ | _ | _ | _ | _ | _ | _ | d
  · rfl
  · rfl
  · rfl
  · rfl
  · rfl
  · rfl
  · rfl
  · rfl
  · rfl
  · rfl
  · omega

private theorem digitChar_isAsciiAlnum {d : Nat} (hd : d < 10) :
    (Nat.digitChar d).toNat < 128 ∧ ((Nat.digitChar d).isAlphanum || Nat.digitChar d == '_') = true := by
  rcases d with _ | _ | _ | _ | _ | _ | _ | _ | _ | _ | d
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · exact ⟨by decide, rfl⟩
  · omega

private theorem utf8Encode_append_bytes (l₁ l₂ : List Char) :
    (l₁ ++ l₂).utf8Encode.data.toList = l₁.utf8Encode.data.toList ++ l₂.utf8Encode.data.toList := by
  induction l₁ with
  | nil => rfl
  | cons a rest ih =>
    rw [List.cons_append, List.utf8Encode_cons, ByteArray.data_append, Array.toList_append, ih]
    conv => rhs; rw [List.utf8Encode_cons, ByteArray.data_append, Array.toList_append]
    rw [List.append_assoc]

private theorem parseBytesRev_natDigitsRev :
    ∀ n : Nat, parseBytesRev ((natDigitsRev n).reverse.utf8Encode.data.toList.reverse) = n := by
  intro n
  refine Nat.strongRecOn (motive := fun k =>
      parseBytesRev ((natDigitsRev k).reverse.utf8Encode.data.toList.reverse) = k) n ?_
  intro k ih
  cases k with
  | zero => simp [natDigitsRev, parseBytesRev]
  | succ m =>
    unfold natDigitsRev
    rw [List.reverse_cons, utf8Encode_append_bytes,
      digitChar_utf8 (Nat.mod_lt _ (by decide)), List.reverse_append]
    simp only [List.reverse_cons, List.reverse_nil, List.nil_append, List.cons_append, parseBytesRev]
    have hlt : (m + 1) / 10 < m + 1 := Nat.div_lt_self (Nat.succ_pos m) (by decide)
    rw [ih _ hlt]
    have hModLt : (m + 1) % 10 < 10 := Nat.mod_lt _ (by decide)
    have hByte : (UInt8.ofNat (48 + (m + 1) % 10)).toNat = 48 + (m + 1) % 10 := by
      simp [UInt8.toNat_ofNat]
      omega
    rw [hByte]
    omega

private theorem natDigitsRev_all_valid : ∀ n : Nat, ∀ c ∈ natDigitsRev n,
    c.toNat < 128 ∧ (c.isAlphanum || c == '_') = true := by
  intro n
  refine Nat.strongRecOn (motive := fun k => ∀ c ∈ natDigitsRev k,
      c.toNat < 128 ∧ (c.isAlphanum || c == '_') = true) n ?_
  intro k ih c hc
  cases k with
  | zero => simp [natDigitsRev] at hc
  | succ m =>
    unfold natDigitsRev at hc
    cases hc with
    | head => exact digitChar_isAsciiAlnum (Nat.mod_lt _ (by decide))
    | tail _ htl =>
      exact ih ((m + 1) / 10) (Nat.div_lt_self (Nat.succ_pos m) (by decide)) c htl

private theorem helperDecimal_parseBytes (n : Nat) :
    parseBytesRev ((helperDecimal n).toByteArray.data.toList.reverse) = n := by
  cases n with
  | zero => rfl
  | succ m =>
    unfold helperDecimal
    rw [String.toByteArray_ofList]
    exact parseBytesRev_natDigitsRev (m + 1)

private theorem helperDecimal_all_valid (n : Nat) :
    ∀ c ∈ (helperDecimal n).toList, c.toNat < 128 ∧ (c.isAlphanum || c == '_') = true := by
  cases n with
  | zero =>
    intro c hc
    cases List.mem_singleton.mp hc
    exact ⟨by decide, rfl⟩
  | succ m =>
    intro c hc
    unfold helperDecimal at hc
    rw [String.toList_ofList] at hc
    exact natDigitsRev_all_valid (m + 1) c (List.mem_reverse.mp hc)

theorem helperSymbolName_injective {i j : Nat}
    (h : helperSymbolName i = helperSymbolName j) : i = j := by
  unfold helperSymbolName at h
  have hB := congrArg (fun s => s.toByteArray.data.toList) h
  simp only [String.toByteArray_append, ByteArray.data_append, Array.toList_append] at hB
  have hDec := List.append_cancel_left hB
  have hP := congrArg (fun bs => parseBytesRev bs.reverse) hDec
  rwa [helperDecimal_parseBytes i, helperDecimal_parseBytes j] at hP

theorem helperSymbolName_ne_body (idx : Nat) :
    helperSymbolName idx ≠ LCBJob.bodySymbol.name := by
  intro h
  have hB := congrArg (fun s => s.toByteArray.data.toList) h
  unfold helperSymbolName LCBJob.bodySymbol at hB
  simp only [String.toByteArray_append, ByteArray.data_append, Array.toList_append] at hB
  have h9 := congrArg (fun bs => bs[9]?) hB
  cases h9

private theorem helperSymbolName_valid (idx : Nat) :
    (let name := helperSymbolName idx
     !name.isEmpty && name.toList.all (fun c => c.toNat < 128 && (c.isAlphanum || c == '_'))
       && (name.toList.head!.isAlpha || name.toList.head! == '_')) = true := by
  have hPref : ("concrete_fn_".toList ++ (helperDecimal idx).toList) = (helperSymbolName idx).toList := by
    unfold helperSymbolName
    rw [String.toList_append]
  have hNonEmpty : (helperSymbolName idx).isEmpty = false := by
    cases hE : (helperSymbolName idx).isEmpty
    · rfl
    · have h := String.isEmpty_iff.mp hE
      have hL := congrArg String.toList h
      rw [← hPref] at hL
      cases hL
  have hAll : (helperSymbolName idx).toList.all (fun c => c.toNat < 128 && (c.isAlphanum || c == '_')) = true := by
    rw [← hPref, List.all_append, Bool.and_eq_true]
    refine ⟨by decide, List.all_eq_true.mpr ?_⟩
    intro c hc
    obtain ⟨h1, h2⟩ := helperDecimal_all_valid idx c hc
    exact Bool.and_eq_true_iff.mpr ⟨decide_eq_true h1, h2⟩
  have hHead : (helperSymbolName idx).toList.head! = 'c' := by
    rw [← hPref]
    rfl
  dsimp only
  rw [hNonEmpty, hAll, hHead]
  rfl

/-- Every unreachable-helper job produced by `helperJob` passes `validateJob` unconditionally. -/
theorem helperJob_validateJob (idx : Nat) :
    validateJob (helperJob idx) = .ok () := by
  have hSym := helperSymbolName_valid idx
  unfold validateJob validateJobWithWork helperJob helperSymbol
  dsimp only
  have hSym' : (let name := helperSymbolName idx
      !name.isEmpty && name.toList.all (fun c => c.toNat < 128 && (c.isAlphanum || c == '_')) &&
        (name.toList.head!.isAlpha || name.toList.head! == '_')) = true := hSym
  change ((do
      if ("aarch64-apple-darwin-leaf-int-v1" != "aarch64-apple-darwin-leaf-int-v1") then
        throw (CompileError.unsupportedTarget "aarch64-apple-darwin-leaf-int-v1")
      if (1 != 1 || "ssa-int-v2" != "ssa-int-v2" || "a64-leaf-v2" != "a64-leaf-v2" ||
          "stack-baseline-v1" != "stack-baseline-v1" ||
          "lcb-foundations-dev1" != "lcb-foundations-dev1" ||
          compilerBuildIdentity != compilerBuildIdentity) then
        throw (CompileError.unsupported "job version, semantics or compiler revision")
      if !((!((helperSymbolName idx).isEmpty) &&
            (helperSymbolName idx).toList.all (fun c => c.toNat < 128 && (c.isAlphanum || c == '_')) &&
            ((helperSymbolName idx).toList.head!.isAlpha || (helperSymbolName idx).toList.head! == '_'))) ||
          ("concrete").isEmpty then
        throw (CompileError.invalidJob "invalid symbol identity")
      if !(#[] : Array String).isEmpty || !(#[] : Array String).isEmpty then
        throw (CompileError.unsupported "imports or optimization facts in a leaf job")
      let work ← (validateSourceWithWork unreachableHelperBody).mapError CompileError.admission
      if planAbi unreachableHelperBody != planAbi unreachableHelperBody then
        throw (CompileError.invalidJob "ABI plan does not match source signature/profile")
      if planFrame unreachableHelperBody != planFrame unreachableHelperBody then
        throw (CompileError.invalidJob "frame plan does not match source definitions")
      pure ()
      return work) : Except CompileError Nat).map (fun _ => ()) = .ok ()
  dsimp only at hSym'
  rw [hSym']
  with_unfolding_all rfl

private theorem list_mapM_option_some {α β : Type} {f : α → Option β} {xs : List α}
    (hAll : ∀ x ∈ xs, ∃ y, f x = some y) :
    ∃ ys, xs.mapM f = some ys := by
  induction xs with
  | nil => exact ⟨[], rfl⟩
  | cons a rest ih =>
    obtain ⟨b, hb⟩ := hAll a List.mem_cons_self
    obtain ⟨bs, hbs⟩ := ih fun x hx => hAll x (List.mem_cons_of_mem _ hx)
    refine ⟨b :: bs, ?_⟩
    simp only [List.mapM_cons, bind, Option.bind, pure, hb, hbs]

private theorem list_mapM_except_ok {α β ε : Type} {f : α → Except ε β} {xs : List α}
    (hAll : ∀ x ∈ xs, ∃ y, f x = .ok y) :
    ∃ ys, xs.mapM f = .ok ys := by
  induction xs with
  | nil => exact ⟨[], rfl⟩
  | cons a rest ih =>
    obtain ⟨b, hb⟩ := hAll a List.mem_cons_self
    obtain ⟨bs, hbs⟩ := ih fun x hx => hAll x (List.mem_cons_of_mem _ hx)
    refine ⟨b :: bs, ?_⟩
    simp only [List.mapM_cons, bind, Except.bind, pure, Except.pure, hb, hbs]

private theorem alist_lookup_mem_local {κ α : Type} [DecidableEq κ] {l : AList κ α}
    {k : κ} {v : α} (h : AList.lookup l k = some v) : (k, v) ∈ l := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup] at h
    split at h
    · rename_i heq; subst heq; cases Option.some.inj h; exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (ih h)

private theorem alist_lookup_isSome_of_mem {κ α : Type} [DecidableEq κ] {l : AList κ α}
    {k : κ} {v : α} (h : (k, v) ∈ l) : ∃ v', AList.lookup l k = some v' := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup]
    split
    · exact ⟨v', rfl⟩
    · rename_i hne
      cases h with
      | head => exact absurd rfl hne
      | tail _ htl => exact ih htl

private theorem find?_some_of_mem {α : Type} {xs : List α} {p : α → Bool}
    (hEx : ∃ x ∈ xs, p x = true) :
    ∃ x, xs.find? p = some x ∧ x ∈ xs ∧ p x = true := by
  induction xs with
  | nil => obtain ⟨_, hm, _⟩ := hEx; cases hm
  | cons a rest ih =>
    simp only [List.find?]
    cases hpa : p a
    · obtain ⟨x, hx, hpx⟩ := hEx
      cases hx with
      | head => rw [hpa] at hpx; cases hpx
      | tail _ htl =>
        obtain ⟨y, hy, hymem, hpy⟩ := ih ⟨x, htl, hpx⟩
        exact ⟨y, hy, List.mem_cons_of_mem _ hymem, hpy⟩
    · exact ⟨a, rfl, List.mem_cons_self, hpa⟩

private theorem mem_indexed_left {α : Type} {l : List α} {p : Nat × α}
    (h : p ∈ indexed l) : p.2 ∈ l := by
  have go : ∀ n (xs : List α), p ∈ Backend.Runtime.indexedFrom n xs → p.2 ∈ xs := by
    intro n xs hm
    induction xs generalizing n with
    | nil => cases hm
    | cons a rest ih =>
      simp only [Backend.Runtime.indexedFrom, List.mem_cons] at hm
      rcases hm with rfl | htl
      · exact List.mem_cons_self
      · exact List.mem_cons_of_mem _ (ih (n + 1) htl)
  exact go 0 l h

private theorem mem_indexed_exists {α : Type} {l : List α} {x : α} (h : x ∈ l) :
    ∃ n, (n, x) ∈ indexed l := by
  have go : ∀ k (xs : List α), x ∈ xs → ∃ n, (n, x) ∈ Backend.Runtime.indexedFrom k xs := by
    intro k xs hm
    induction xs generalizing k with
    | nil => cases hm
    | cons a rest ih =>
      cases hm with
      | head => exact ⟨k, List.mem_cons_self⟩
      | tail _ htl =>
        obtain ⟨n, hn⟩ := ih (k + 1) htl
        exact ⟨n, List.mem_cons_of_mem _ hn⟩
  exact go 0 l h

private theorem indexed_map_fst_nodup {α : Type} (l : List α) :
    ((indexed l).map Prod.fst).Nodup := by
  have go : ∀ n (xs : List α), ((Backend.Runtime.indexedFrom n xs).map Prod.fst).Nodup ∧
      ∀ m ∈ (Backend.Runtime.indexedFrom n xs).map Prod.fst, n ≤ m := by
    intro n xs
    induction xs generalizing n with
    | nil => exact ⟨List.nodup_nil, fun _ hm => nomatch hm⟩
    | cons a rest ih =>
      obtain ⟨hnd, hge⟩ := ih (n + 1)
      refine ⟨?_, ?_⟩
      · simp only [Backend.Runtime.indexedFrom, List.map_cons, List.nodup_cons]
        exact ⟨fun hmem => by have := hge n hmem; omega, hnd⟩
      · intro m hm
        simp only [Backend.Runtime.indexedFrom, List.map_cons, List.mem_cons] at hm
        rcases hm with rfl | htl
        · exact Nat.le_refl _
        · have := hge m htl; omega
  exact (go 0 l).1

private theorem indexed_map_snd {α : Type} (l : List α) :
    (indexed l).map Prod.snd = l := by
  have go : ∀ n (xs : List α), (Backend.Runtime.indexedFrom n xs).map Prod.snd = xs := by
    intro n xs
    induction xs generalizing n with
    | nil => rfl
    | cons a rest ih =>
      simp only [Backend.Runtime.indexedFrom, List.map_cons, ih]
  exact go 0 l

private theorem mem_zipIdx_of_mem {α : Type} {xs : List α} {x : α} (h : x ∈ xs) :
    ∃ idx, (x, idx) ∈ xs.zipIdx := by
  have go : ∀ k (ys : List α), x ∈ ys → ∃ idx, (x, idx) ∈ ys.zipIdx k := by
    intro k ys hm
    induction ys generalizing k with
    | nil => cases hm
    | cons a rest ih =>
      cases hm with
      | head => exact ⟨k, List.mem_cons_self⟩
      | tail _ htl =>
        obtain ⟨idx, hidx⟩ := ih (k + 1) htl
        exact ⟨idx, List.mem_cons_of_mem _ hidx⟩
  exact go 0 xs h


private theorem lookup_legacy_functions {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} (bir : BIR lang profile) (fn : FnId) :
    AList.lookup bir.toLegacy.functions fn =
      (AList.lookup bir.functions fn).map (fun (locals, graph) => (locals, BIR.toLegacyGraph graph)) := by
  simp only [BIR.toLegacy]
  induction bir.functions with
  | nil => rfl
  | cons entry entries ih =>
    obtain ⟨key, locals, graph⟩ := entry
    by_cases h : key = fn <;> simp [AList.lookup, h, ih]

private theorem legacy_additionalJobs {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) :
    buildAdditionalJobs bir.toLegacy = additionalJobsFor bir.entry bir.functions := by
  unfold buildAdditionalJobs additionalJobsFor BIR.toLegacy
  dsimp only
  rw [List.filter_map]
  simp only [indexed, legacy_indexedFrom_map, List.map_map]
  rfl

private theorem adapter_checks_clear {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {bir : BIR lang profile} (wf : bir.WF (language := language))
    {fn locals graph} (present : (fn, locals, graph) ∈ bir.functions) :
    ∀ block ∈ graph.blocks.toList, ∀ op ∈ block.body, OpClear op := by
  let normalized : NormalizedCFG lang := ⟨graph.entry, graph.blocks.toList.map fun block =>
    ⟨block.id, block.params, block.body, RegTerminator.ofBIR bir.sites.size block.ending,
      block.boundaryOrigins⟩⟩
  have hNormMem : (fn, locals, normalized) ∈ (RegisterIR.bir bir).normalize.functions :=
    List.mem_map.mpr ⟨_, present, rfl⟩
  have formed := (wf.1.2.2.2.2.2.2.2.2.2.2 _ hNormMem).2.2.2
  obtain ⟨_, _, _, _, _, formed⟩ := formed
  intro block hb op ho
  have hb' : (⟨block.id, block.params, block.body, RegTerminator.ofBIR bir.sites.size block.ending,
      block.boundaryOrigins⟩ : Block (Sigma (SSAValue _)) (SSAOp lang) (RegTerminator lang)) ∈ normalized.blocks :=
    List.mem_map.mpr ⟨block, hb, rfl⟩
  obtain ⟨i, hi⟩ := mem_zipIdx_of_mem ho
  have good := ((formed _ hb').2.2.2.2 _ hi).1
  cases op with
  | synthetic => trivial
  | located origin inst =>
    unfold ssaOpLocalOk at good
    exact (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp good).1).1

/-- Transfer successful final emission to the legacy encoder after agreement on its guards. -/
theorem emitUnvalidated_toLegacy {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {bir : BIR lang profile} {output : LCBInput profile}
    (wf : bir.WF (language := language))
    (legacySupported : legacyFirstUnsupported (language := language) bir.toLegacy = none)
    (legacyLinking : bir.toLegacy.requiresLCBLinking = false)
    (emitted : emitBIRUnvalidated (language := language) bir = .ok output) :
    emitUnvalidated (language := language) bir.toLegacy = .ok output := by
  unfold emitBIRUnvalidated at emitted
  unfold emitUnvalidated
  have slots : bir.toLegacy.sites = bir.sites := rfl
  rw [slots]
  cases backend : (profile.backend != .lcb)
  · simp only [backend, Bool.false_eq_true, ↓reduceIte] at emitted ⊢
    by_cases capacity : LCBInput.trapCapacity < bir.sites.size
    · simp only [capacity, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at emitted
      cases emitted
    simp only [capacity, ↓reduceIte, legacyLinking, legacySupported, Bool.false_eq_true]
    simp only [capacity, ↓reduceIte] at emitted
    cases linking : bir.requiresLCBLinking
    · simp only [linking, Bool.false_eq_true, ↓reduceIte] at emitted
      cases supported : firstUnsupported (language := language) bir with
      | some cause =>
        simp only [supported, throw, throwThe, MonadExceptOf.throw] at emitted
        cases emitted
      | none =>
        simp only [supported] at emitted
        have diag : siteDiagnostics bir.toLegacy = bir.sites.toList.mapM (·.diagnosticLine bir.project) := rfl
        rw [diag, show bir.toLegacy.entry = bir.entry from rfl, lookup_legacy_functions, legacy_additionalJobs]
        cases diagnostic : bir.sites.toList.mapM (·.diagnosticLine bir.project) with
        | none =>
          simp only [diagnostic, throw, throwThe, MonadExceptOf.throw] at emitted
          cases emitted
        | some diagnostics =>
          simp only [diagnostic] at emitted ⊢
          cases lookup : AList.lookup bir.functions bir.entry with
          | none =>
            simp only [lookup, throw, throwThe, MonadExceptOf.throw] at emitted
            cases emitted
          | some pair =>
            obtain ⟨locals, graph⟩ := pair
            have fnMem := AList.lookup_mem lookup
            have ready := firstUnsupported_collapseStorageReady supported
            have adapt := adaptGraph_toLegacy language graph (ready _ fnMem) (adapter_checks_clear wf fnMem)
            simp only [lookup] at emitted
            simp only [Option.map_some]
            rw [← adapt]
            exact emitted
    · simp only [linking, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at emitted
      cases emitted
  · simp only [backend, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at emitted
    cases emitted

private theorem getElem?_some_of_lt {α : Type} {xs : List α} {k : Nat} (h : k < xs.length) :
    ∃ x, xs[k]? = some x ∧ x ∈ xs :=
  ⟨xs[k], List.getElem?_eq_getElem h, List.getElem_mem h⟩

private theorem getElem?_indexed_lt {α : Type} {xs : List α} {k : Nat} {x : α}
    (h : (k, x) ∈ indexed xs) : k < xs.length := by
  have go : ∀ n (ys : List α), (k, x) ∈ Backend.Runtime.indexedFrom n ys →
      n ≤ k ∧ k < n + ys.length := by
    intro n ys hm
    induction ys generalizing n with
    | nil => cases hm
    | cons a rest ih =>
      simp only [Backend.Runtime.indexedFrom, List.mem_cons, Prod.mk.injEq] at hm
      rcases hm with ⟨rfl, rfl⟩ | htl
      · exact ⟨Nat.le_refl _, by simp⟩
      · obtain ⟨hle, hlt⟩ := ih (n + 1) htl
        exact ⟨by omega, by simp; omega⟩
  have h0 := (go 0 xs h).2
  simpa using h0

private theorem list_nodup_map_of_inj {α β : Type} {f : α → β} {xs : List α}
    (hnd : xs.Nodup) (hinj : ∀ a b, f a = f b → a = b) : (xs.map f).Nodup := by
  induction xs with
  | nil => exact List.nodup_nil
  | cons a rest ih =>
    rw [List.nodup_cons] at hnd
    rw [List.map_cons, List.nodup_cons]
    refine ⟨?_, ih hnd.2⟩
    intro hmem
    obtain ⟨b, hb, heq⟩ := List.mem_map.mp hmem
    exact hnd.1 (hinj b a heq ▸ hb)

private theorem list_forM_except_ok_iff {α ε : Type} {f : α → Except ε Unit} (xs : List α) :
    xs.forM f = .ok () ↔ ∀ x ∈ xs, f x = .ok () := by
  induction xs with
  | nil =>
    constructor
    · intro _ _ hm; cases hm
    · intro _; rfl
  | cons a rest ih =>
    unfold List.forM
    cases hfa : f a with
    | error e =>
      simp only [bind, Except.bind]
      constructor
      · intro h; cases h
      · intro hall
        have := hall a List.mem_cons_self
        rw [hfa] at this
        cases this
    | ok u =>
      cases u
      simp only [bind, Except.bind]
      rw [ih]
      constructor
      · intro hrest x hx
        cases hx with
        | head => exact hfa
        | tail _ htl => exact hrest x htl
      · intro hall x hx
        exact hall x (List.mem_cons_of_mem _ hx)

/-- Every `BIR` whose trap entries all bind in `bir.project` resolves to exact diagnostic lines. -/
theorem siteDiagnostics_of_sites_bind {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile}
    (hBind : ∀ site ∈ bir.sites.toList, ∃ span, site.origin.lexical.Binds bir.project span) :
    ∃ diagnostics, siteDiagnostics bir = some diagnostics := by
  apply list_mapM_option_some
  intro entry hEntry
  obtain ⟨span, hSpan⟩ := hBind entry hEntry
  obtain ⟨file, _, hSite⟩ := runtimeSite_of_binds hSpan
  exact ⟨renderTrapLine entry.kind ⟨entry.origin.operation, ⟨file.path.render.text, entry.origin.lexical.line, entry.origin.lexical.col⟩⟩,
    by simp [TrapEntry.diagnosticLine, hSite]⟩

/-! ### Legacy refusal theorems and agreement with `emitGuarded`

Commit 5 deletes the legacy variants with the old registry. -/

theorem emitUnvalidated_refusal_capacity {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : LCBInput.trapCapacity < bir.sites.size) :
    emitUnvalidated (language := language) bir =
      .error (.resource (LCBInput.trapCapacityRefusal bir.sites.size)) := by
  unfold emitUnvalidated
  simp [hBackend, hCap, throw, throwThe, MonadExceptOf.throw, bind, Except.bind]

theorem emitUnvalidated_refusal_linking {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = true) :
    emitUnvalidated (language := language) bir = .error .lcbLinkingUnavailable := by
  unfold emitUnvalidated
  simp [hBackend, hCap, hLink, throw, throwThe, MonadExceptOf.throw, bind, Except.bind]

theorem emitUnvalidated_refusal_firstUnsupported {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = false)
    (hSup : legacyFirstUnsupported (language := language) bir = some cause) :
    emitUnvalidated (language := language) bir = .error (.unsupportedFeature profile cause) := by
  unfold emitUnvalidated
  simp [hBackend, hCap, hLink, hSup, throw, throwThe, MonadExceptOf.throw]

theorem emit_refusal_capacity {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : LCBInput.trapCapacity < bir.sites.size) :
    emit (language := language) bir =
      .error (.resource (LCBInput.trapCapacityRefusal bir.sites.size)) := by
  unfold emit
  rw [emitUnvalidated_refusal_capacity hBackend hCap]
  rfl

theorem emit_refusal_linking {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = true) :
    emit (language := language) bir = .error .lcbLinkingUnavailable := by
  unfold emit
  rw [emitUnvalidated_refusal_linking hBackend hCap hLink]
  rfl

theorem emit_refusal_firstUnsupported {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {cause : FeatureCause profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = false)
    (hSup : legacyFirstUnsupported (language := language) bir = some cause) :
    emit (language := language) bir = .error (.unsupportedFeature profile cause) := by
  unfold emit
  rw [emitUnvalidated_refusal_firstUnsupported hBackend hCap hLink hSup]
  rfl

theorem emit_refusal_invalidJob {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LCBInput profile} {reason : CompileError}
    (hUnval : emitUnvalidated (language := language) bir = .ok output)
    (hVal : validateJobs output = .error reason) :
    emit (language := language) bir = .error (.invalidLCBJob reason) := by
  unfold emit
  rw [hUnval]
  simp [hVal, Except.mapError, bind, Except.bind]

/-- On every `.lcb` profile, `EmitLCB.emit` agrees identically with
`Concrete.Interfaces.emitGuarded EmitLCB.emitUnvalidated`. -/
theorem emit_eq_emitGuarded {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat} (bir : LegacyBIR lang ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) :
    emit (language := language) bir =
      emitGuarded (language := language) (emitUnvalidated (language := language)) bir := by
  unfold emitGuarded
  by_cases hCap : LCBInput.trapCapacity < bir.sites.size
  · simp only [hCap, ↓reduceIte]
    exact emit_refusal_capacity (language := language) rfl hCap
  · simp only [hCap, ↓reduceIte]
    cases hLink : bir.requiresLCBLinking
    · simp only [Bool.false_eq_true, ↓reduceIte]
      cases hSup : legacyFirstUnsupported (language := language) bir with
      | some cause =>
        exact emit_refusal_firstUnsupported (language := language) rfl hCap hLink hSup
      | none =>
        rfl
    · simp only [↓reduceIte]
      exact emit_refusal_linking (language := language) rfl hCap hLink

/-- Every output accepted by `EmitLCB.emit` passes `validateJob` on `output.body` and on
every job in `output.additionalJobs`. -/
theorem emit_validated_jobs {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LCBInput profile}
    (h : emit (language := language) bir = .ok output) :
    validateJob (LCBJob.lcbFunctionJob output.body) = .ok () ∧
      ∀ pair ∈ output.additionalJobs, validateJob pair.2 = .ok () := by
  unfold emit at h
  cases hUnval : emitUnvalidated (language := language) bir with
  | error e => rw [hUnval] at h; cases h
  | ok out =>
    rw [hUnval] at h
    cases hVal : validateJobs out with
    | error reason =>
      simp [hVal, Except.mapError, bind, Except.bind] at h
    | ok u =>
      cases u
      simp only [hVal, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
      subst h
      unfold validateJobs at hVal
      cases hBody : validateJob (LCBJob.lcbFunctionJob out.body) with
      | error e => rw [hBody] at hVal; cases hVal
      | ok u' =>
        cases u'
        rw [hBody] at hVal
        exact ⟨rfl, (list_forM_except_ok_iff out.additionalJobs).mp hVal⟩

theorem emitBIRUnvalidated_refusal_capacity {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : LCBInput.trapCapacity < bir.sites.size) :
    emitBIRUnvalidated (language := language) bir =
      .error (.resource (LCBInput.trapCapacityRefusal bir.sites.size)) := by
  unfold emitBIRUnvalidated
  simp [hBackend, hCap, throw, throwThe, MonadExceptOf.throw, bind, Except.bind]

theorem emitBIRUnvalidated_refusal_linking {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = true) :
    emitBIRUnvalidated (language := language) bir = .error .lcbLinkingUnavailable := by
  unfold emitBIRUnvalidated
  simp [hBackend, hCap, hLink, throw, throwThe, MonadExceptOf.throw, bind, Except.bind]

theorem emitBIRUnvalidated_refusal_firstUnsupported {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {cause : FeatureCause profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = false)
    (hSup : firstUnsupported (language := language) bir = some cause) :
    emitBIRUnvalidated (language := language) bir = .error (.unsupportedFeature profile cause) := by
  unfold emitBIRUnvalidated
  simp [hBackend, hCap, hLink, hSup, throw, throwThe, MonadExceptOf.throw]

theorem emitBIR_refusal_capacity {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : LCBInput.trapCapacity < bir.sites.size) :
    emitBIR (language := language) bir =
      .error (.resource (LCBInput.trapCapacityRefusal bir.sites.size)) := by
  unfold emitBIR
  rw [emitBIRUnvalidated_refusal_capacity hBackend hCap]
  rfl

theorem emitBIR_refusal_linking {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = true) :
    emitBIR (language := language) bir = .error .lcbLinkingUnavailable := by
  unfold emitBIR
  rw [emitBIRUnvalidated_refusal_linking hBackend hCap hLink]
  rfl

theorem emitBIR_refusal_firstUnsupported {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {cause : FeatureCause profile}
    (hBackend : profile.backend = .lcb)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = false)
    (hSup : firstUnsupported (language := language) bir = some cause) :
    emitBIR (language := language) bir = .error (.unsupportedFeature profile cause) := by
  unfold emitBIR
  rw [emitBIRUnvalidated_refusal_firstUnsupported hBackend hCap hLink hSup]
  rfl

theorem emitBIR_refusal_invalidJob {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {output : LCBInput profile} {reason : CompileError}
    (hUnval : emitBIRUnvalidated (language := language) bir = .ok output)
    (hVal : validateJobs output = .error reason) :
    emitBIR (language := language) bir = .error (.invalidLCBJob reason) := by
  unfold emitBIR
  rw [hUnval]
  simp [hVal, Except.mapError, bind, Except.bind]

theorem emitBIR_validated_jobs {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {output : LCBInput profile}
    (h : emitBIR (language := language) bir = .ok output) :
    validateJob (LCBJob.lcbFunctionJob output.body) = .ok () ∧
      ∀ pair ∈ output.additionalJobs, validateJob pair.2 = .ok () := by
  unfold emitBIR at h
  cases hUnval : emitBIRUnvalidated (language := language) bir with
  | error e => rw [hUnval] at h; cases h
  | ok out =>
    rw [hUnval] at h
    cases hVal : validateJobs out with
    | error reason =>
      simp [hVal, Except.mapError, bind, Except.bind] at h
    | ok u =>
      cases u
      simp only [hVal, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
      subst h
      unfold validateJobs at hVal
      cases hBody : validateJob (LCBJob.lcbFunctionJob out.body) with
      | error e => rw [hBody] at hVal; cases hVal
      | ok u' =>
        cases u'
        rw [hBody] at hVal
        exact ⟨rfl, (list_forM_except_ok_iff out.additionalJobs).mp hVal⟩

/-! ### Structural invariants of `emitUnvalidated` (all non-refinement conjuncts of `LCBEncoding`) -/

private theorem additionalJobsFor_keys {A : Type} (entry : FnId) (functions : AList FnId A) :
    List.map Prod.fst (additionalJobsFor entry functions) =
      (List.map Prod.fst functions).filter (· != entry) := by
  unfold additionalJobsFor
  rw [List.map_map]
  have h1 : (indexed (functions.filter fun fn => fn.1 != entry)).map
      (Prod.fst ∘ fun (pair : Nat × (FnId × A)) =>
        (pair.2.1, helperJob pair.1)) =
      ((indexed (functions.filter fun fn => fn.1 != entry)).map Prod.snd).map Prod.fst := by
    rw [List.map_map]
    rfl
  rw [h1, indexed_map_snd, List.filter_map]
  rfl

private theorem additionalJobsFor_symbols_nodup {A : Type} (entry : FnId) (functions : AList FnId A) (body : Source.Function) :
    ((LCBJob.lcbFunctionJob body :: List.map Prod.snd (additionalJobsFor entry functions)).map
      (fun job => job.code.symbol.name)).Nodup := by
  rw [List.map_cons, List.nodup_cons]
  have hMap : (List.map Prod.snd (additionalJobsFor entry functions)).map (fun job => job.code.symbol.name) =
      ((indexed (functions.filter fun fn => fn.1 != entry)).map Prod.fst).map
        helperSymbolName := by
    unfold additionalJobsFor
    rw [List.map_map, List.map_map, List.map_map]
    rfl
  rw [hMap]
  refine ⟨?_, list_nodup_map_of_inj (indexed_map_fst_nodup _) (fun _ _ h => helperSymbolName_injective h)⟩
  intro hMem
  obtain ⟨idx, _, hEq⟩ := List.mem_map.mp hMem
  exact helperSymbolName_ne_body idx hEq

/-- Every successful `emitUnvalidated` on a `LegacyBIR.WF` program satisfies `profile.backend = .lcb`,
`legacyFirstUnsupported = none`, and all 8 structural conjuncts of `LCBEncoding` (everything except
`BehaviorRefinement`, which belongs to unit P6b). -/
theorem emitUnvalidated_structural {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LCBInput profile}
    (hWF : LegacyBIR.WF (language := language) bir)
    (h : emitUnvalidated (language := language) bir = .ok output) :
    profile.backend = .lcb ∧
    legacyFirstUnsupported (language := language) bir = none ∧
    ((LCBJob.lcbFunctionJob output.body :: List.map Prod.snd output.additionalJobs).map
      (fun job => job.code.symbol.name)).Nodup ∧
    output.sites = bir.sites ∧
    output.RuntimeMatches bir.project ∧
    (List.map Prod.fst bir.functions).Nodup ∧
    (bir.entry :: List.map Prod.fst output.additionalJobs).Nodup ∧
    (∀ fn, fn ∈ List.map Prod.fst bir.functions ↔ fn ∈ bir.entry :: List.map Prod.fst output.additionalJobs) ∧
    bir.requiresLCBLinking = false ∧
    bir.TrapSlotsWF := by
  unfold emitUnvalidated at h
  cases hBack : (profile.backend != .lcb)
  · have hBackendEq : profile.backend = .lcb := by
      cases hb : profile.backend
      · rw [hb] at hBack; cases hBack
      · rfl
    simp only [hBack, Bool.false_eq_true, ↓reduceIte] at h
    by_cases hCap : LCBInput.trapCapacity < bir.sites.size
    · simp only [hCap, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
      cases h
    · simp only [hCap, ↓reduceIte] at h
      cases hLink : bir.requiresLCBLinking
      · simp only [hLink, Bool.false_eq_true, ↓reduceIte] at h
        cases hSup : legacyFirstUnsupported (language := language) bir with
        | some cause =>
          simp only [hSup, throw, throwThe, MonadExceptOf.throw] at h
          cases h
        | none =>
          simp only [hSup] at h
          cases hDiag : siteDiagnostics bir with
          | none =>
            simp only [hDiag, throw, throwThe, MonadExceptOf.throw] at h
            cases h
          | some diagnostics =>
            simp only [hDiag] at h
            cases hFn : AList.lookup bir.functions bir.entry with
            | none =>
              simp only [hFn, throw, throwThe, MonadExceptOf.throw] at h
              cases h
            | some fnPair =>
              rcases fnPair with ⟨locals, graph⟩
              simp only [hFn] at h
              cases hBody : adaptGraph language graph with
              | error e =>
                simp only [hBody, bind, Except.bind] at h
                cases h
              | ok body =>
                simp only [hBody, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
                subst h
                have hFnsNd : (List.map Prod.fst bir.functions).Nodup :=
                  hWF.registerFormation.functions_nodup
                have hEntryMem : bir.entry ∈ List.map Prod.fst bir.functions :=
                  hWF.registerFormation.entry_mem
                have hAddKeys := additionalJobsFor_keys bir.entry bir.functions
                have hAddNd : (bir.entry :: List.map Prod.fst (buildAdditionalJobs bir)).Nodup := by
                  change (bir.entry :: List.map Prod.fst (additionalJobsFor bir.entry bir.functions)).Nodup
                  rw [hAddKeys, List.nodup_cons]
                  refine ⟨?_, hFnsNd.filter _⟩
                  intro hMem
                  have hf := List.mem_filter.mp hMem
                  simp at hf
                have hBiject : ∀ fn, fn ∈ List.map Prod.fst bir.functions ↔
                    fn ∈ bir.entry :: List.map Prod.fst (buildAdditionalJobs bir) := by
                  intro fn
                  change _ ↔ _ ∈ bir.entry :: List.map Prod.fst (additionalJobsFor bir.entry bir.functions)
                  rw [hAddKeys, List.mem_cons, List.mem_filter]
                  constructor
                  · intro hIn
                    by_cases hEq : fn = bir.entry
                    · exact Or.inl hEq
                    · exact Or.inr ⟨hIn, bne_iff_ne.mpr hEq⟩
                  · rintro (rfl | ⟨hIn, _⟩)
                    · exact hEntryMem
                    · exact hIn
                exact ⟨hBackendEq, rfl, additionalJobsFor_symbols_nodup bir.entry bir.functions body, rfl,
                  ⟨diagnostics, hDiag, rfl⟩, hFnsNd, hAddNd, hBiject, rfl, hWF.trapSlotsWF⟩
      · simp only [hLink, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
        cases h
  · simp only [hBack, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
    cases h

/-- Every successful `emitBIRUnvalidated` on a `BIR.WF` program satisfies `profile.backend = .lcb`,
`firstUnsupported = none`, and all 8 structural conjuncts of `LCBEncoding` (everything except
`BehaviorRefinement`, which belongs to unit P6b). -/
theorem emitBIRUnvalidated_structural {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {output : LCBInput profile}
    (hWF : BIR.WF (language := language) bir)
    (h : emitBIRUnvalidated (language := language) bir = .ok output) :
    profile.backend = .lcb ∧
    firstUnsupported (language := language) bir = none ∧
    ((LCBJob.lcbFunctionJob output.body :: List.map Prod.snd output.additionalJobs).map
      (fun job => job.code.symbol.name)).Nodup ∧
    output.sites = bir.sites ∧
    output.RuntimeMatches bir.project ∧
    (List.map Prod.fst bir.functions).Nodup ∧
    (bir.entry :: List.map Prod.fst output.additionalJobs).Nodup ∧
    (∀ fn, fn ∈ List.map Prod.fst bir.functions ↔ fn ∈ bir.entry :: List.map Prod.fst output.additionalJobs) ∧
    bir.requiresLCBLinking = false ∧
    bir.TrapSlotsWF := by
  unfold emitBIRUnvalidated at h
  cases hBack : (profile.backend != .lcb)
  · have hBackendEq : profile.backend = .lcb := by
      cases hb : profile.backend
      · rw [hb] at hBack; cases hBack
      · rfl
    simp only [hBack, Bool.false_eq_true, ↓reduceIte] at h
    by_cases hCap : LCBInput.trapCapacity < bir.sites.size
    · simp only [hCap, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
      cases h
    · simp only [hCap, ↓reduceIte] at h
      cases hLink : bir.requiresLCBLinking
      · simp only [hLink, Bool.false_eq_true, ↓reduceIte] at h
        cases hSup : firstUnsupported (language := language) bir with
        | some cause =>
          simp only [hSup, throw, throwThe, MonadExceptOf.throw] at h
          cases h
        | none =>
          simp only [hSup] at h
          cases hDiag : (bir.sites.toList.mapM (·.diagnosticLine bir.project)) with
          | none =>
            simp only [hDiag, throw, throwThe, MonadExceptOf.throw] at h
            cases h
          | some diagnostics =>
            simp only [hDiag] at h
            cases hFn : AList.lookup bir.functions bir.entry with
            | none =>
              simp only [hFn, throw, throwThe, MonadExceptOf.throw] at h
              cases h
            | some fnPair =>
              rcases fnPair with ⟨locals, graph⟩
              simp only [hFn] at h
              cases hBody : Final.adaptGraph language graph with
              | error e =>
                simp only [hBody, bind, Except.bind] at h
                cases h
              | ok body =>
                simp only [hBody, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
                subst h
                have hFnsNd : (List.map Prod.fst bir.functions).Nodup :=
                  by simpa [RegisterIR.normalize, List.map_map, Function.comp_def] using hWF.1.1
                have hEntryMem : bir.entry ∈ List.map Prod.fst bir.functions :=
                  List.mem_map.mpr ⟨(bir.entry, locals, graph), alist_lookup_mem_local hFn, rfl⟩
                have hAddKeys := additionalJobsFor_keys bir.entry bir.functions
                have hAddNd : (bir.entry :: List.map Prod.fst (additionalJobsFor bir.entry bir.functions)).Nodup := by
                  change (bir.entry :: List.map Prod.fst (additionalJobsFor bir.entry bir.functions)).Nodup
                  rw [hAddKeys, List.nodup_cons]
                  refine ⟨?_, hFnsNd.filter _⟩
                  intro hMem
                  have hf := List.mem_filter.mp hMem
                  simp at hf
                have hBiject : ∀ fn, fn ∈ List.map Prod.fst bir.functions ↔
                    fn ∈ bir.entry :: List.map Prod.fst (additionalJobsFor bir.entry bir.functions) := by
                  intro fn
                  change _ ↔ _ ∈ bir.entry :: List.map Prod.fst (additionalJobsFor bir.entry bir.functions)
                  rw [hAddKeys, List.mem_cons, List.mem_filter]
                  constructor
                  · intro hIn
                    by_cases hEq : fn = bir.entry
                    · exact Or.inl hEq
                    · exact Or.inr ⟨hIn, bne_iff_ne.mpr hEq⟩
                  · rintro (rfl | ⟨hIn, _⟩)
                    · exact hEntryMem
                    · exact hIn
                exact ⟨hBackendEq, rfl, additionalJobsFor_symbols_nodup bir.entry bir.functions body, rfl,
                  ⟨diagnostics, hDiag, rfl⟩, hFnsNd, hAddNd, hBiject, rfl, hWF.2.1⟩
      · simp only [hLink, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
        cases h
  · simp only [hBack, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
    cases h

/-! ### Legacy totality and refusal proofs

Commit 5 deletes the legacy proof variants with the old registry entry. -/

/-- If `target` is reachable from `entry` and `dom` dominates `target` (no path from `entry`
to `target` avoids `dom`), then `dom` itself is reachable from `entry`. -/
theorem graphPath_hits_dominator {α : Type} [DecidableEq α]
    {nodes : List α} {edges : List (α × α)} {entry dom target : α}
    (hReach : GraphPath nodes edges none entry target)
    (hDom : ¬ GraphPath nodes edges (some dom) entry target) :
    GraphPath nodes edges none entry dom := by
  induction hReach with
  | refl hMem _ =>
    by_cases hEq : dom = entry
    · subst hEq
      exact .refl hMem (by intro h; cases h)
    · exact absurd (.refl hMem (fun h => hEq (Option.some.inj h))) hDom
  | @snoc b c hPrev hEdge hMem _ ih =>
    by_cases hEq : dom = c
    · subst hEq
      exact .snoc hPrev hEdge hMem (by intro h; cases h)
    · apply ih
      intro hPrevAvoid
      exact hDom (.snoc hPrevAvoid hEdge hMem (fun h => hEq (Option.some.inj h)))

private theorem decodeLiteralWord_some_of_ok {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {ty : language.operands.Ty}
    {lit : Literal language.operands.Ty ty}
    (hOk : legacyReadLiteralOk language (lang := lang) ⟨ty, .literal lit⟩ = true) :
    ∃ val, decodeLiteralWord language lit = some val := by
  change (language.literal ty lit.encoding).isSome = true at hOk
  cases hl : language.literal ty lit.encoding with
  | none => rw [hl] at hOk; cases hOk
  | some v => exact ⟨_, by unfold decodeLiteralWord; rw [hl]; rfl⟩

private theorem mem_reachableBlocks_entry {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : LegacyBIRGraph lang} {entryBlk : BIRBlock lang}
    (hMem : entryBlk ∈ graph.blocks.toList) (hId : entryBlk.id = graph.entry) :
    graph.entry ∈ LegacyBIR.reachableBlocks graph := by
  unfold LegacyBIR.reachableBlocks
  rw [mem_reachGraph_iff]
  exact .refl (List.mem_map.mpr ⟨entryBlk, hMem, hId⟩) (by intro h; cases h)

private theorem mem_reachableBlocks_succ {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : LegacyBIRGraph lang} {blk tgt : BIRBlock lang} {edge : BIREdge lang}
    (hReach : blk.id ∈ LegacyBIR.reachableBlocks graph)
    (hBlk : blk ∈ graph.blocks.toList) (hEdge : edge ∈ blk.ending.successors)
    (hTgt : tgt ∈ graph.blocks.toList) (hTgtId : tgt.id = edge.target) :
    edge.target ∈ LegacyBIR.reachableBlocks graph := by
  unfold LegacyBIR.reachableBlocks at hReach ⊢
  rw [mem_reachGraph_iff] at hReach ⊢
  refine .snoc hReach ?_ (List.mem_map.mpr ⟨tgt, hTgt, hTgtId⟩) (by intro h; cases h)
  exact List.mem_flatMap.mpr ⟨blk, hBlk, List.mem_map.mpr ⟨edge, hEdge, rfl⟩⟩

private theorem mem_reachableFunctions_entry {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {bir : LegacyBIR lang profile}
    (hEntry : bir.entry ∈ List.map Prod.fst bir.functions) :
    bir.entry ∈ bir.reachableFunctions := by
  unfold LegacyBIR.reachableFunctions
  rw [mem_reachGraph_iff]
  exact .refl hEntry (by intro h; cases h)

private theorem block_eq_of_id_eq {Ty : Type} {lang : LoweringLanguage Ty}
    {xs : List (BIRBlock lang)} (hnd : (xs.map Block.id).Nodup)
    {b₁ b₂ : BIRBlock lang} (h₁ : b₁ ∈ xs) (h₂ : b₂ ∈ xs) (hid : b₁.id = b₂.id) :
    b₁ = b₂ := by
  induction xs with
  | nil => cases h₁
  | cons a rest ih =>
    rw [List.map_cons, List.nodup_cons] at hnd
    cases h₁ with
    | head =>
      cases h₂ with
      | head => rfl
      | tail _ h2t => exact absurd (hid ▸ List.mem_map.mpr ⟨b₂, h2t, rfl⟩) hnd.1
    | tail _ h1t =>
      cases h₂ with
      | head => exact absurd (hid.symm ▸ List.mem_map.mpr ⟨b₁, h1t, rfl⟩) hnd.1
      | tail _ h2t => exact ih hnd.2 h1t h2t

private theorem block_in_orderedReachable {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : LegacyBIRGraph lang} {blocks : List (BIRBlock lang)}
    (hOrd : orderedReachableBlocks graph = some blocks)
    (hNodup : (graph.blocks.toList.map Block.id).Nodup)
    {blk : BIRBlock lang} (hBlk : blk ∈ graph.blocks.toList)
    (hReach : blk.id ∈ LegacyBIR.reachableBlocks graph) :
    blk ∈ blocks := by
  unfold orderedReachableBlocks at hOrd
  cases hFind : graph.blocks.toList.find? (·.id == graph.entry) with
  | none => rw [hFind] at hOrd; cases hOrd
  | some entryBlk =>
    rw [hFind] at hOrd
    cases Option.some.inj hOrd
    by_cases hEq : blk.id = graph.entry
    · have hEntryMem : entryBlk ∈ graph.blocks.toList := List.mem_of_find?_eq_some hFind
      have hEntryId : entryBlk.id = graph.entry := eq_of_beq (by simpa using List.find?_some hFind)
      have hBlkEq := block_eq_of_id_eq hNodup hBlk hEntryMem (hEq.trans hEntryId.symm)
      subst hBlkEq
      exact List.mem_cons_self
    · apply List.mem_cons_of_mem
      exact List.mem_filter.mpr ⟨hBlk, by
        simp only [Bool.and_eq_true, bne_iff_ne, ne_eq, List.contains_eq_mem, decide_eq_true_eq]
        exact ⟨hEq, hReach⟩⟩

private theorem orderedReachable_mem_subset {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : LegacyBIRGraph lang} {blocks : List (BIRBlock lang)}
    (hOrd : orderedReachableBlocks graph = some blocks)
    {blk : BIRBlock lang} (hBlk : blk ∈ blocks) :
    blk ∈ graph.blocks.toList ∧ blk.id ∈ LegacyBIR.reachableBlocks graph := by
  unfold orderedReachableBlocks at hOrd
  cases hFind : graph.blocks.toList.find? (·.id == graph.entry) with
  | none => rw [hFind] at hOrd; cases hOrd
  | some entryBlk =>
    rw [hFind] at hOrd
    cases Option.some.inj hOrd
    cases hBlk with
    | head =>
      have hMem := List.mem_of_find?_eq_some hFind
      have hId : blk.id = graph.entry := eq_of_beq (by simpa using List.find?_some hFind)
      exact ⟨hMem, hId ▸ mem_reachableBlocks_entry hMem hId⟩
    | tail _ hTail =>
      have hf := List.mem_filter.mp hTail
      simp only [Bool.and_eq_true, bne_iff_ne, List.contains_eq_mem, decide_eq_true_eq] at hf
      exact ⟨hf.1, hf.2.2⟩

/-- Classification of any reachable instruction when `legacyFirstUnsupported = none` on an LCB profile:
it is `.read`, `.arithmetic` (plain/wrapping add/sub/mul on an `inWordProfile` integer type),
or `.addWithOverflow` on an `inWordProfile` integer type. -/
private theorem supported_lcb_inst_shape {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {fn : FnId} {locals : LocalTypes language.operands.Ty}
    {graph : LegacyBIRGraph lang} {blk : BIRBlock lang} {op : LocatedOp (LegacySSAInst lang)} {idx : Nat}
    (hBackend : profile.backend = .lcb)
    (hFn : (fn, locals, graph) ∈ bir.functions)
    (hEntryReach : fn ∈ bir.reachableFunctions)
    (hBlk : blk ∈ graph.blocks.toList)
    (hBlkReach : blk.id ∈ LegacyBIR.reachableBlocks graph)
    (hOp : (op, idx) ∈ blk.body.zipIdx)
    (hLocal : legacyInstLocalOk language bir.declarations profile.memoryTarget bir.signatures locals op.instruction = true)
    (hAllSup : ∀ cause ∈ bir.featureCandidates (language := language),
      BackendPolicy.FeatureSupported profile.policyProfile cause.feature) :
    (∀ id ty, (id, ty) ∈ op.instruction.defs → ∃ off, (id, off) ∈ instDefs op.instruction) ∧
    (∀ norm base,
      (∀ r ∈ op.instruction.reads, ∃ opnd, emitRead language norm r.2 = .ok opnd) →
      ∃ insts, emitInst language norm base op.instruction = .ok insts) := by
  rw [legacyInstLocalOk_eq] at hLocal
  have hBodyLocal := (Bool.and_eq_true_iff.mp hLocal).2
  have hER : (bir.reachableFunctions.contains fn && (LegacyBIR.reachableBlocks graph).contains blk.id) = true := by
    simp only [Bool.and_eq_true, List.contains_eq_mem, decide_eq_true_eq]
    exact ⟨hEntryReach, hBlkReach⟩
  have hPolicyLcb : profile.policyProfile.backend = .lcb := by
    unfold Profile.policyProfile
    cases hb : profile.backend
    · rw [hb] at hBackend; cases hBackend
    · rfl
  let wCand : language.operands.Ty → List (FeatureCause profile) := fun ty =>
    match language.scalarType ty with
    | some (.int intTy) => [.unsupportedWidth intTy fn (.instruction blk.id idx)]
    | _ => []
  have hInstIn : ∀ c : FeatureCause profile,
      c ∈ ((match op.instruction with
        | @LegacySSAInst.op _ _ opcode types ty _ _ _ addresses =>
          (if addresses.isEmpty then [.unsupportedStorage .registerOnly fn (.instruction blk.id idx)]
           else [.unsupportedStorage .addressOperand fn (.instruction blk.id idx)]) ++
          [.unsupportedOperation (Operator.policyOperation opcode) fn (.instruction blk.id idx)] ++
          (wCand ty ++ types.flatMap wCand ++ addresses.flatMap (fun p => wCand p.1))
        | .addWithOverflow t _ _ _ _ =>
          [.unsupportedOperation .addWithOverflow fn (.instruction blk.id idx),
           .unsupportedWidth t fn (.instruction blk.id idx)]
        | .load (ty := ty) _ _ =>
          .unsupportedStorage .load fn (.instruction blk.id idx) :: wCand ty
        | .store (ty := ty) _ _ =>
          .unsupportedStorage .store fn (.instruction blk.id idx) :: wCand ty
        | .beginLifetime _ => [.unsupportedStorage .beginLifetime fn (.instruction blk.id idx)]
        | .endLifetime _ => [.unsupportedStorage .endLifetime fn (.instruction blk.id idx)]
        | .destructure (ty := ty) src bindings =>
          let form := match src with
            | .register _ => BackendPolicy.StorageForm.destructureRegister
            | .materialized _ => .destructureMaterialized
          .unsupportedStorage form fn (.instruction blk.id idx) ::
            (wCand ty ++ bindings.flatMap (fun (_, ⟨fty, _⟩) => wCand fty))
        | .call callee dst args =>
          let form :=
            if !(bir.reachableFunctions.contains fn && (LegacyBIR.reachableBlocks graph).contains blk.id) then
              BackendPolicy.CallForm.unreachableCall
            else if (AList.lookup bir.functions callee).isSome then .reachableInternalCall
            else .foreignCall
          .unsupportedCall form (some callee) fn (.instruction blk.id idx) ::
            (dst.toList.flatMap (fun d => wCand d.1) ++ args.flatMap (fun a => wCand a.1))) :
        List (FeatureCause profile)) →
      BackendPolicy.FeatureSupported profile.policyProfile c.feature := by
    intro c hc
    apply hAllSup
    unfold LegacyBIR.featureCandidates
    refine List.mem_flatMap.mpr ⟨(fn, locals, graph), hFn, ?_⟩
    apply List.mem_append_right
    refine List.mem_flatMap.mpr ⟨blk, hBlk, ?_⟩
    apply List.mem_append_left
    apply List.mem_append_right
    exact List.mem_flatMap.mpr ⟨(op, idx), hOp, hc⟩
  have hWidthProf : ∀ {t : IntTy},
      BackendPolicy.FeatureSupported profile.policyProfile (.intWidth t) → inWordProfile t = true := by
    intro t ht
    unfold BackendPolicy.FeatureSupported BackendPolicy.IntWidthSupported
      BackendPolicy.supportsIntWidth at ht
    dsimp only at ht
    rw [hPolicyLcb] at ht
    exact ht
  cases hInst : op.instruction with
  | op dst fop args addresses =>
    rename_i opcode types ty
    rw [hInst] at hBodyLocal hInstIn
    have hSig := (Bool.and_eq_true_iff.mp hBodyLocal).1
    have hOpSup := hInstIn (.unsupportedOperation (Operator.policyOperation opcode) fn (.instruction blk.id idx))
      (by simp)
    have hAddrEmpty : addresses.isEmpty = true := by
      cases hAe : addresses.isEmpty
      · have hBad := hInstIn (.unsupportedStorage .addressOperand fn (.instruction blk.id idx))
          (by simp [hAe])
        cases hBad
      · rfl
    cases opcode with
    | read =>
      refine ⟨?_, ?_⟩
      · intro id _ hid
        cases List.mem_singleton.mp hid
        exact ⟨0, List.mem_cons_self⟩
      · intro norm base hReads
        simp only [opcodeSignatureOk, Bool.and_eq_true] at hSig
        cases types with
        | nil => simp [hAddrEmpty] at hSig
        | cons t0 rest =>
          cases rest with
          | nil =>
            cases args with
            | cons arg restArgs =>
              cases restArgs with
              | nil =>
                obtain ⟨arg', hArg⟩ := hReads ⟨t0, arg⟩ List.mem_cons_self
                unfold emitInst
                simp only [hAddrEmpty, Bool.not_true, Bool.false_eq_true, ↓reduceIte, hArg,
                  bind, Except.bind, pure, Except.pure]
                exact ⟨_, rfl⟩
          | cons _ _ => simp [hAddrEmpty] at hSig
    | arithmetic mOp =>
      have hWrap : ∃ wOp, wrapOpOfMachineOp mOp = some wOp := by
        cases mOp with
        | plain ao =>
          cases ao with
          | add => exact ⟨.add, rfl⟩
          | sub => exact ⟨.sub, rfl⟩
          | mul => exact ⟨.mul, rfl⟩
          | div | rem | shl | shr => cases hOpSup
        | wrapping wo =>
          cases wo with
          | add => exact ⟨.add, rfl⟩
          | sub => exact ⟨.sub, rfl⟩
          | mul => exact ⟨.mul, rfl⟩
        | saturating _ => cases hOpSup
      obtain ⟨wOp, hWOp⟩ := hWrap
      refine ⟨?_, ?_⟩
      · intro id _ hid
        cases List.mem_singleton.mp hid
        exact ⟨3, List.mem_cons_self⟩
      · intro norm base hReads
        simp only [opcodeSignatureOk, Bool.and_eq_true] at hSig
        cases types with
        | nil => simp [hAddrEmpty] at hSig
        | cons t0 rest =>
          cases rest with
          | nil => simp [hAddrEmpty] at hSig
          | cons t1 rest2 =>
            cases rest2 with
            | nil =>
              have hIsInt : isIntType language ty = true := by
                simp [hAddrEmpty] at hSig
                exact hSig.2.1.1
              cases hSc : language.scalarType ty with
              | none => simp [isIntType, hSc] at hIsInt
              | some ct =>
                cases ct with
                | int t =>
                  have htSup : BackendPolicy.FeatureSupported profile.policyProfile (.intWidth t) :=
                    hInstIn (.unsupportedWidth t fn (.instruction blk.id idx)) (by
                      simp only [wCand, hSc, List.mem_append, List.mem_cons, List.not_mem_nil, or_false]
                      exact Or.inr (Or.inl (Or.inl trivial)))
                  have htProf := hWidthProf htSup
                  cases args with
                  | cons lhs r1 =>
                    cases r1 with
                    | cons rhs r2 =>
                      cases r2 with
                      | nil =>
                        obtain ⟨lhs', hLhs⟩ := hReads ⟨t0, lhs⟩ List.mem_cons_self
                        obtain ⟨rhs', hRhs⟩ := hReads ⟨t1, rhs⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
                        unfold emitInst
                        simp only [hAddrEmpty, Bool.not_true, Bool.false_eq_true, ↓reduceIte,
                          hWOp, hSc, htProf, hLhs, hRhs, bind, Except.bind, pure, Except.pure]
                        exact ⟨_, rfl⟩
                | bool | char | unit => simp [isIntType, hSc] at hIsInt
            | cons _ _ => simp [hAddrEmpty] at hSig
    | named _ => cases hOpSup
  | addWithOverflow t dst flag lhs rhs =>
    rw [hInst] at hInstIn
    have htProf := hWidthProf (hInstIn (.unsupportedWidth t fn (.instruction blk.id idx))
      (List.mem_cons_of_mem _ List.mem_cons_self))
    refine ⟨?_, ?_⟩
    · intro id _ hid
      simp only [LegacySSAInst.defs, List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at hid
      rcases hid with ⟨rfl, _⟩ | ⟨rfl, _⟩
      · exact ⟨3, List.mem_cons_self⟩
      · exact ⟨5, List.mem_cons_of_mem _ List.mem_cons_self⟩
    · intro norm base hReads
      obtain ⟨lhs', hLhs⟩ := hReads ⟨lang.intTy t, lhs⟩ List.mem_cons_self
      obtain ⟨rhs', hRhs⟩ := hReads ⟨lang.intTy t, rhs⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
      unfold emitInst
      simp only [htProf, Bool.not_true, Bool.false_eq_true, ↓reduceIte, hLhs, hRhs,
        bind, Except.bind, pure, Except.pure]
      exact ⟨_, rfl⟩
  | load _ _ =>
    rw [hInst] at hInstIn
    cases hInstIn (.unsupportedStorage .load fn (.instruction blk.id idx)) List.mem_cons_self
  | store _ _ =>
    rw [hInst] at hInstIn
    cases hInstIn (.unsupportedStorage .store fn (.instruction blk.id idx)) List.mem_cons_self
  | beginLifetime _ =>
    rw [hInst] at hInstIn
    cases hInstIn (.unsupportedStorage .beginLifetime fn (.instruction blk.id idx)) List.mem_cons_self
  | endLifetime _ =>
    rw [hInst] at hInstIn
    cases hInstIn (.unsupportedStorage .endLifetime fn (.instruction blk.id idx)) List.mem_cons_self
  | destructure src _ =>
    rw [hInst] at hInstIn
    cases src with
    | register _ =>
      cases hInstIn (.unsupportedStorage .destructureRegister fn (.instruction blk.id idx)) List.mem_cons_self
    | materialized _ =>
      cases hInstIn (.unsupportedStorage .destructureMaterialized fn (.instruction blk.id idx)) List.mem_cons_self
  | call callee _ _ =>
    rw [hInst] at hInstIn
    cases hCal : (AList.lookup bir.functions callee).isSome with
    | true =>
      have hBad := hInstIn (.unsupportedCall .reachableInternalCall (some callee) fn (.instruction blk.id idx)) (by
        dsimp only
        rw [hER, hCal]
        exact List.mem_cons_self)
      cases hBad
    | false =>
      have hBad := hInstIn (.unsupportedCall .foreignCall (some callee) fn (.instruction blk.id idx)) (by
        dsimp only
        rw [hER, hCal]
        exact List.mem_cons_self)
      cases hBad

/-- Universal totality theorem for `EmitLCB.emitUnvalidated`: every well-formed LCB `BIR`
within trap capacity, without reachable cross-function calls, and with `legacyFirstUnsupported = none`
succeeds in `emitUnvalidated` (producing a `Source.Function` and validated `additionalJobs`
satisfying all structural conjuncts of `LCBEncoding`). -/
theorem emitUnvalidated_ok_of_wf {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hWF : LegacyBIR.WF (language := language) bir)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = false)
    (hSup : legacyFirstUnsupported (language := language) bir = none) :
    ∃ output, emitUnvalidated (language := language) bir = .ok output := by
  obtain ⟨diagnostics, hDiag⟩ := siteDiagnostics_of_sites_bind hWF.sites_bind
  have hEntryMem := hWF.registerFormation.entry_mem
  have hEntryLook : ∃ entryVal, AList.lookup bir.functions bir.entry = some entryVal := by
    obtain ⟨⟨fn, locals, graph⟩, hMem, hEq⟩ := List.mem_map.mp hEntryMem
    dsimp only at hEq
    subst hEq
    exact alist_lookup_isSome_of_mem hMem
  obtain ⟨⟨locals, graph⟩, hFnLook⟩ := hEntryLook
  have hFnMem : (bir.entry, locals, graph) ∈ bir.functions := alist_lookup_mem_local hFnLook
  let normGraphCfg : LegacyNormalizedCFG lang :=
    ⟨graph.entry, graph.blocks.toList.map fun b =>
      ⟨b.id, b.params, b.body, LegacyRegTerminator.ofBIR bir.sites.size b.ending, b.boundaryOrigins⟩⟩
  have hNormMem : (bir.entry, locals, normGraphCfg) ∈ (LegacyRegisterIR.bir bir).normalize.functions := by
    unfold LegacyRegisterIR.normalize
    exact List.mem_map.mpr ⟨(bir.entry, locals, graph), hFnMem, rfl⟩
  have hFnFormed := hWF.registerFormation.2.2.2.2.2.2.2.2.2.2 _ hNormMem
  have hNodesNodup : (graph.blocks.toList.map Block.id).Nodup := by
    have hnd := hFnFormed.2.2.1
    rw [List.map_map] at hnd
    exact hnd
  obtain ⟨sig, _, ⟨normEntry, hNormEntryMem, hNormEntryId, _⟩, _, _, hNormBlks⟩ := hFnFormed.2.2.2
  obtain ⟨entryBlk, hEntryBlkMem, hEntryBlkEq⟩ := List.mem_map.mp hNormEntryMem
  have hEntryId : entryBlk.id = graph.entry := (congrArg Block.id hEntryBlkEq).trans hNormEntryId
  obtain ⟨foundEntry, hFindEntry, _, _⟩ :=
    find?_some_of_mem (p := (·.id == graph.entry)) ⟨entryBlk, hEntryBlkMem, beq_iff_eq.mpr hEntryId⟩
  let blocks := foundEntry :: (graph.blocks.toList.filter fun blk =>
    blk.id != graph.entry && (LegacyBIR.reachableBlocks graph).contains blk.id)
  have hOrd : orderedReachableBlocks graph = some blocks := by
    simp [orderedReachableBlocks, hFindEntry, blocks]
  have hNormNodesEq : normGraphCfg.blocks.map Block.id = graph.blocks.toList.map Block.id := by
    simp [normGraphCfg, List.map_map]
  have hNormEdgesEq :
      (normGraphCfg.blocks.flatMap fun blk => blk.ending.successors.map fun edge => (blk.id, edge.target)) =
      (graph.blocks.toList.flatMap fun blk => blk.ending.successors.map fun edge => (blk.id, edge.target)) := by
    simp only [normGraphCfg, List.flatMap_map]
    congr 1
    funext blk
    cases blk.ending with
    | trap _ => simp [LegacyRegTerminator.ofBIR]; split <;> rfl
    | jump _ | branch _ _ _ | ret _ => rfl
  let defs := functionDefTable normGraphCfg
  let gNodes := graph.blocks.toList.map Block.id
  let gEdges := graph.blocks.toList.flatMap fun blk => blk.ending.successors.map fun edge => (blk.id, edge.target)
  have hBlkSpec : ∀ blk ∈ graph.blocks.toList,
      (∀ edge ∈ blk.ending.successors,
        ∃ tgt ∈ graph.blocks.toList, tgt.id = edge.target ∧
          edge.arguments.map Sigma.fst = tgt.params.map Sigma.fst) ∧
      (∀ r ∈ blk.ending.regReads, legacyReadLiteralOk language r = true) ∧
      (∀ use ∈ (LegacyRegTerminator.ofBIR bir.sites.size blk.ending).regUses,
        ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
          defSite.DominatesUse gNodes gEdges graph.entry ⟨blk.id, .term⟩) ∧
      (∀ pair ∈ blk.body.zipIdx,
        legacyInstLocalOk language bir.declarations profile.memoryTarget bir.signatures locals pair.1.instruction = true ∧
        ∀ use ∈ pair.1.instruction.regUses,
          ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
            defSite.DominatesUse gNodes gEdges graph.entry ⟨blk.id, .inst pair.2⟩) := by
    intro blk hBlk
    have hnb : (⟨blk.id, blk.params, blk.body, LegacyRegTerminator.ofBIR bir.sites.size blk.ending,
        blk.boundaryOrigins⟩ : Block _ _ (LegacyRegTerminator lang)) ∈ normGraphCfg.blocks :=
      List.mem_map.mpr ⟨blk, hBlk, rfl⟩
    obtain ⟨hSucc, _, hTermReads, hTermUses, hBody⟩ := hNormBlks _ hnb
    refine ⟨?_, ?_, ?_, ?_⟩
    · intro edge hEdge
      have hEdgeNorm : edge ∈ (LegacyRegTerminator.ofBIR bir.sites.size blk.ending).successors := by
        cases hEnd : blk.ending with
        | jump e => rw [hEnd] at hEdge; exact hEdge
        | branch _ y n => rw [hEnd] at hEdge; exact hEdge
        | ret _ => rw [hEnd] at hEdge; cases hEdge
        | trap _ => rw [hEnd] at hEdge; cases hEdge
      obtain ⟨ntgt, hntgt, hntgtId, hntgtArgs⟩ := hSucc edge hEdgeNorm
      obtain ⟨tgt, hTgtMem, hTgtEq⟩ := List.mem_map.mp hntgt
      refine ⟨tgt, hTgtMem, (congrArg Block.id hTgtEq).trans hntgtId, ?_⟩
      exact hntgtArgs.trans (congrArg (List.map Sigma.fst) (congrArg Block.params hTgtEq).symm)
    · intro r hr
      have hrNorm : r ∈ (LegacyRegTerminator.ofBIR bir.sites.size blk.ending).reads := by
        cases hEnd : blk.ending with
        | jump e => rw [hEnd] at hr; exact hr
        | branch _ y n => rw [hEnd] at hr; exact hr
        | ret v => cases v <;> (rw [hEnd] at hr; exact hr)
        | trap _ => rw [hEnd] at hr; cases hr
      exact hTermReads r hrNorm
    · intro use huse
      obtain ⟨defSite, hLook, hDom⟩ := hTermUses use huse
      rw [hNormNodesEq, hNormEdgesEq] at hDom
      exact ⟨defSite, hLook, hDom⟩
    · intro pair hPair
      obtain ⟨hLoc, hUses⟩ := hBody pair hPair
      refine ⟨hLoc, fun use huse => ?_⟩
      obtain ⟨defSite, hLook, hDom⟩ := hUses use huse
      rw [hNormNodesEq, hNormEdgesEq] at hDom
      exact ⟨defSite, hLook, hDom⟩
  have hAllSup := (legacyFirstUnsupported_none_iff (language := language) bir).mp hSup
  have hEntryReach := mem_reachableFunctions_entry hEntryMem
  let paramCount := match blocks with | entryBlk :: _ => entryBlk.params.length | [] => 0
  let entryHasPreds := hasIncomingEdge blocks graph.entry
  let offset := if entryHasPreds then 1 else 0
  let indices := blockIndexTable offset blocks
  let splits := collectSplitEdges offset blocks indices
  have hIndexOfMem : ∀ blk ∈ blocks, ∃ idx, AList.lookup indices blk.id = some idx := by
    intro blk hBlk
    obtain ⟨n, hn⟩ := mem_indexed_exists hBlk
    exact alist_lookup_isSome_of_mem (List.mem_map.mpr ⟨(n, blk), hn, rfl⟩)
  have hSuccIndex : ∀ blk ∈ blocks, ∀ edge ∈ blk.ending.successors,
      ∃ idx, AList.lookup indices edge.target = some idx := by
    intro blk hBlk edge hEdge
    obtain ⟨hBlkGraph, hBlkReach⟩ := orderedReachable_mem_subset hOrd hBlk
    obtain ⟨tgt, hTgtGraph, hTgtId, _⟩ := (hBlkSpec blk hBlkGraph).1 edge hEdge
    have hTgtReach := mem_reachableBlocks_succ hBlkReach hBlkGraph hEdge hTgtGraph hTgtId
    have hTgtMem := block_in_orderedReachable hOrd hNodesNodup hTgtGraph (hTgtId.symm ▸ hTgtReach)
    rw [← hTgtId]
    exact hIndexOfMem tgt hTgtMem
  -- Show `normalizeGraph graph` succeeds and characterize every normalized block and incoming edge.
  have hRealBlocksOk : ∃ realBlocks,
      (indexed blocks).mapM (normalizeBlock offset indices splits) = .ok realBlocks := by
    apply list_mapM_except_ok
    intro pair hPair
    rcases pair with ⟨j, blk⟩
    have hBlkMem : blk ∈ blocks := mem_indexed_left hPair
    unfold normalizeBlock normalizeTerm
    cases hEnd : blk.ending with
    | ret v => exact ⟨_, rfl⟩
    | trap slot => exact ⟨_, rfl⟩
    | jump edge =>
      obtain ⟨tgtIdx, hTgt⟩ := hSuccIndex blk hBlkMem edge (by simp [hEnd, LegacyBIRTerm.successors])
      dsimp only
      rw [hTgt]
      exact ⟨_, rfl⟩
    | branch test yes no =>
      obtain ⟨yesIdx, hYes⟩ := hSuccIndex blk hBlkMem yes (by simp [hEnd, LegacyBIRTerm.successors])
      obtain ⟨noIdx, hNo⟩ := hSuccIndex blk hBlkMem no (by simp [hEnd, LegacyBIRTerm.successors])
      dsimp only
      rw [hYes, hNo]
      cases splits.find? (·.predIndex == offset + j) <;> exact ⟨_, rfl⟩
  obtain ⟨realBlocks, hRealBlocks⟩ := hRealBlocksOk
  let splitBlocks : List (NormBlock lang) := splits.map fun sp =>
    { sourceId := none, params := [], body := [], term := .jump sp.targetIndex sp.arguments }
  let trampoline : List (NormBlock lang) :=
    if entryHasPreds then
      [{ sourceId := none, params := [], body := [], term := .jumpEntryParams 1 paramCount }]
    else []
  let norm : NormGraph lang :=
    { paramCount, entryHasPreds, blocks := trampoline ++ realBlocks ++ splitBlocks }
  have hNormOk : normalizeGraph graph = .ok norm := by
    unfold normalizeGraph
    simp only [hOrd]
    rw [hRealBlocks]
    rfl
  -- Correspondence between `blocks` and `realBlocks`: every `blk ∈ blocks` appears in `realBlocks`
  -- with the exact same `params` and `body`, and at index `offset + j` in `norm.blocks`.
  have hMapM_elem : ∀ (xs : List (Nat × BIRBlock lang)) (ys : List (NormBlock lang)),
      xs.mapM (normalizeBlock offset indices splits) = .ok ys →
      ys.length = xs.length ∧
      (∀ k, k < xs.length →
        ∃ (nb : NormBlock lang), ys[k]? = some nb ∧
          ∃ (j : Nat) (blk : BIRBlock lang), xs[k]? = some (j, blk) ∧
            nb.sourceId = some blk.id ∧ nb.params = blk.params ∧ nb.body = blk.body ∧
            (∀ t c, nb.term ≠ .jumpEntryParams t c) ∧
            (∀ r, (match nb.term with
              | .ret (some r') => r = r'
              | .jump _ args => r ∈ args
              | .branch test _ yArgs _ nArgs => r = ⟨lang.bool, test⟩ ∨ r ∈ yArgs ∨ r ∈ nArgs
              | _ => False) → r ∈ blk.ending.regReads) ∧
            (∀ tgt args, (nb.term = .jump tgt args ∨
                ∃ test y ya n na, nb.term = .branch test y ya n na ∧
                  ((tgt = y ∧ args = ya) ∨ (tgt = n ∧ args = na))) →
              (args = [] ∧ ∃ sp ∈ splits, sp.predIndex = offset + j ∧ sp.splitIndex = tgt) ∨
              ∃ edge ∈ blk.ending.successors,
                AList.lookup indices edge.target = some tgt ∧ edge.arguments = args)) := by
    intro xs
    induction xs with
    | nil =>
      intro ys h
      cases h
      exact ⟨rfl, fun _ hk => absurd hk (Nat.not_lt_zero _)⟩
    | cons hd tl ih =>
      intro ys h
      rcases hd with ⟨j, blk⟩
      simp only [List.mapM_cons] at h
      cases hTl : tl.mapM (normalizeBlock offset indices splits) with
      | error e =>
        rw [hTl] at h
        cases hHead : normalizeBlock offset indices splits (j, blk) with
        | error _ => rw [hHead] at h; cases h
        | ok _ => simp [hHead, bind, Except.bind] at h
      | ok ytl =>
        rw [hTl] at h
        unfold normalizeBlock at h
        cases hTerm : normalizeTerm indices splits (offset + j) blk.ending with
        | error e =>
          simp only [hTerm, bind, Except.bind] at h
          cases h
        | ok nt =>
          simp only [hTerm, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
          cases h
          obtain ⟨hLen, hRest⟩ := ih ytl hTl
          unfold normalizeTerm at hTerm
          refine ⟨by simp [hLen], ?_⟩
          intro k hk
          cases k with
          | zero =>
            refine ⟨⟨some blk.id, blk.params, blk.body, nt⟩, rfl, j, blk, rfl, rfl, rfl, rfl, ?_, ?_, ?_⟩
            · intro t c hJep
              cases hEnd : blk.ending with
              | ret _ => rw [hEnd] at hTerm; cases hTerm; cases hJep
              | trap _ => rw [hEnd] at hTerm; cases hTerm; cases hJep
              | jump edge =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hLk : AList.lookup indices edge.target with
                | none => rw [hLk] at hTerm; cases hTerm
                | some _ => rw [hLk] at hTerm; cases hTerm; cases hJep
              | branch _ yes no =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hY : AList.lookup indices yes.target with
                | none => rw [hY] at hTerm; cases hTerm
                | some _ =>
                  cases hN : AList.lookup indices no.target with
                  | none => rw [hY, hN] at hTerm; cases hTerm
                  | some _ =>
                    rw [hY, hN] at hTerm; dsimp only at hTerm
                    cases hSp : splits.find? (·.predIndex == offset + j) with
                    | none => rw [hSp] at hTerm; cases hTerm; cases hJep
                    | some _ => rw [hSp] at hTerm; cases hTerm; cases hJep
            · intro r hr
              cases hEnd : blk.ending with
              | ret ov =>
                rw [hEnd] at hTerm; cases hTerm
                cases ov with
                | none => cases hr
                | some r' => subst hr; simp [LegacyBIRTerm.regReads]
              | trap _ => rw [hEnd] at hTerm; cases hTerm; cases hr
              | jump edge =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hLk : AList.lookup indices edge.target with
                | none => rw [hLk] at hTerm; cases hTerm
                | some tgtIdx =>
                  rw [hLk] at hTerm; cases hTerm
                  simpa [LegacyBIRTerm.regReads] using hr
              | branch test yes no =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hY : AList.lookup indices yes.target with
                | none => rw [hY] at hTerm; cases hTerm
                | some yIdx =>
                  cases hN : AList.lookup indices no.target with
                  | none => rw [hY, hN] at hTerm; cases hTerm
                  | some nIdx =>
                    rw [hY, hN] at hTerm; dsimp only at hTerm
                    cases hSp : splits.find? (·.predIndex == offset + j) with
                    | none =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hr with rfl | hya | hna
                      · exact List.mem_cons_self
                      · exact List.mem_cons_of_mem _ (List.mem_append_left _ hya)
                      · exact List.mem_cons_of_mem _ (List.mem_append_right _ hna)
                    | some sp =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hr with rfl | hya | hna
                      · exact List.mem_cons_self
                      · exact List.mem_cons_of_mem _ (List.mem_append_left _ hya)
                      · cases hna
            · intro tgt args hEdgeTerm
              cases hEnd : blk.ending with
              | ret _ =>
                rw [hEnd] at hTerm; cases hTerm
                rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, _⟩
                · cases h1
                · cases h2
              | trap _ =>
                rw [hEnd] at hTerm; cases hTerm
                rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, _⟩
                · cases h1
                · cases h2
              | jump edge =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hLk : AList.lookup indices edge.target with
                | none => rw [hLk] at hTerm; cases hTerm
                | some tgtIdx =>
                  rw [hLk] at hTerm; cases hTerm
                  rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, _⟩
                  · cases h1
                    exact Or.inr ⟨edge, by simp [LegacyBIRTerm.successors], hLk, rfl⟩
                  · cases h2
              | branch test yes no =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hY : AList.lookup indices yes.target with
                | none => rw [hY] at hTerm; cases hTerm
                | some yIdx =>
                  cases hN : AList.lookup indices no.target with
                  | none => rw [hY, hN] at hTerm; cases hTerm
                  | some nIdx =>
                    rw [hY, hN] at hTerm; dsimp only at hTerm
                    cases hSp : splits.find? (·.predIndex == offset + j) with
                    | none =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, hChoice⟩
                      · cases h1
                      · cases h2
                        rcases hChoice with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
                        · exact Or.inr ⟨yes, by simp [LegacyBIRTerm.successors], hY, rfl⟩
                        · exact Or.inr ⟨no, by simp [LegacyBIRTerm.successors], hN, rfl⟩
                    | some sp =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, hChoice⟩
                      · cases h1
                      · cases h2
                        rcases hChoice with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
                        · exact Or.inr ⟨yes, by simp [LegacyBIRTerm.successors], hY, rfl⟩
                        · exact Or.inl ⟨rfl, sp, List.mem_of_find?_eq_some hSp,
                            eq_of_beq (by simpa using List.find?_some hSp), rfl⟩
          | succ k' =>
            exact hRest k' (Nat.lt_of_succ_lt_succ hk)
  obtain ⟨hRealLen, hRealSpec⟩ := hMapM_elem (indexed blocks) realBlocks hRealBlocks
  -- Every reachable `blk ∈ blocks` corresponds to a `nb ∈ norm.blocks` with identical `params` and `body`.
  have hBlkInNorm : ∀ blk ∈ blocks, ∃ nb ∈ norm.blocks, nb.params = blk.params ∧ nb.body = blk.body := by
    intro blk hBlk
    have hEx : ∃ k, k < blocks.length ∧ blocks[k]? = some blk := by
      obtain ⟨k, hk⟩ := List.mem_iff_getElem?.mp hBlk
      have hlt : k < blocks.length := by
        rcases Nat.lt_or_ge k blocks.length with h | h
        · exact h
        · rw [List.getElem?_eq_none h] at hk; cases hk
      exact ⟨k, hlt, hk⟩
    obtain ⟨k, hkLt, hkGet⟩ := hEx
    have hIdxLen : (indexed blocks).length = blocks.length := by
      have h := congrArg List.length (indexed_map_snd blocks)
      simpa only [List.length_map] using h
    obtain ⟨nb, hNbGet, j, blk', hIdxGet, _, hP, hB, _, _, _⟩ := hRealSpec k (hIdxLen.symm ▸ hkLt)
    rw [Backend.Runtime.getElem?_indexed, hkGet] at hIdxGet
    cases hIdxGet
    have hNbReal : nb ∈ realBlocks := List.mem_of_getElem? hNbGet
    exact ⟨nb, List.mem_append_left _ (List.mem_append_right _ hNbReal), hP, hB⟩
  -- Every register `r` defined at a site dominating a reachable block `blk` is in `regIds norm`!
  have hRegIdOfDom : ∀ {blk : BIRBlock lang} {r : Nat} {rty : language.operands.Ty} {usePt : UsePoint},
      blk ∈ blocks →
      (∃ defSite, AList.lookup defs r = some (rty, defSite) ∧
        defSite.DominatesUse gNodes gEdges graph.entry ⟨blk.id, usePt⟩) →
      ∃ slot, regId norm r = some slot := by
    intro blk r rty usePt hBlkMem ⟨defSite, hDefLook, hDom⟩
    obtain ⟨_, hBlkReach⟩ := orderedReachable_mem_subset hOrd hBlkMem
    have hDefBlkReach : defSite.block ∈ LegacyBIR.reachableBlocks graph := by
      unfold DefSite.DominatesUse at hDom
      by_cases hSame : defSite.block = blk.id
      · exact hSame ▸ hBlkReach
      · simp only [hSame, ↓reduceIte] at hDom
        unfold LegacyBIR.reachableBlocks at hBlkReach ⊢
        rw [mem_reachGraph_iff] at hBlkReach ⊢
        exact graphPath_hits_dominator hBlkReach hDom
    have hDefIn := alist_lookup_mem_local hDefLook
    unfold defs functionDefTable at hDefIn
    obtain ⟨nDefBlk, hNDefBlkMem, hInBlk⟩ := List.mem_flatMap.mp hDefIn
    obtain ⟨defBlk, hDefBlkGraph, hDefBlkEq⟩ := List.mem_map.mp hNDefBlkMem
    have hDefBlkId : defBlk.id = nDefBlk.id := congrArg Block.id hDefBlkEq
    have hDefBlkParams : defBlk.params = nDefBlk.params := congrArg Block.params hDefBlkEq
    have hDefBlkBody : defBlk.body = nDefBlk.body := congrArg Block.body hDefBlkEq
    rcases List.mem_append.mp hInBlk with hParam | hBodyDef
    · obtain ⟨p, hpMem, hpEq⟩ := List.mem_map.mp hParam
      have hSiteEq : defSite = ⟨nDefBlk.id, .param⟩ := (Prod.mk.inj (Prod.mk.inj hpEq).2).2.symm
      have hIdEq : p.2.id = r := (Prod.mk.inj hpEq).1
      have hDefReach : defBlk.id ∈ LegacyBIR.reachableBlocks graph := by
        rw [hDefBlkId, ← (show defSite.block = nDefBlk.id by rw [hSiteEq])]
        exact hDefBlkReach
      have hDefInBlocks := block_in_orderedReachable hOrd hNodesNodup hDefBlkGraph hDefReach
      obtain ⟨nb, hNbMem, hNbParams, _⟩ := hBlkInNorm defBlk hDefInBlocks
      obtain ⟨j, hj⟩ := mem_indexed_exists hNbMem
      obtain ⟨k, hk⟩ := mem_indexed_exists (show p ∈ nb.params by rw [hNbParams, hDefBlkParams]; exact hpMem)
      have hInRegIds : (r, if j == 0 then k else blockBase norm j + k) ∈ regIds norm := by
        unfold regIds
        refine List.mem_flatMap.mpr ⟨(j, nb), hj, ?_⟩
        apply List.mem_append_left
        exact List.mem_map.mpr ⟨(k, p), hk, by cases p; dsimp only; exact congrArg (·, _) hIdEq⟩
      exact alist_lookup_isSome_of_mem hInRegIds
    · obtain ⟨⟨defOp, defIdx⟩, hDefOpMem, hOpDef⟩ := List.mem_flatMap.mp hBodyDef
      obtain ⟨⟨defId, defTy⟩, hIdInDefs, hDefPairEq⟩ := List.mem_map.mp hOpDef
      have hSiteEq : defSite = ⟨nDefBlk.id, .inst defIdx⟩ := (Prod.mk.inj (Prod.mk.inj hDefPairEq).2).2.symm
      have hIdEq : defId = r := (Prod.mk.inj hDefPairEq).1
      have hDefReach : defBlk.id ∈ LegacyBIR.reachableBlocks graph := by
        rw [hDefBlkId, ← (show defSite.block = nDefBlk.id by rw [hSiteEq])]
        exact hDefBlkReach
      have hDefInBlocks := block_in_orderedReachable hOrd hNodesNodup hDefBlkGraph hDefReach
      have hDefOpInBlk : (defOp, defIdx) ∈ defBlk.body.zipIdx := by
        rw [hDefBlkBody]; exact hDefOpMem
      obtain ⟨hDefsCov, _⟩ := supported_lcb_inst_shape hBackend hFnMem hEntryReach hDefBlkGraph
        hDefReach hDefOpInBlk ((hBlkSpec defBlk hDefBlkGraph).2.2.2 (defOp, defIdx) hDefOpInBlk).1 hAllSup
      obtain ⟨off, hOff⟩ := hDefsCov defId defTy hIdInDefs
      obtain ⟨nb, hNbMem, _, hNbBody⟩ := hBlkInNorm defBlk hDefInBlocks
      obtain ⟨j, hj⟩ := mem_indexed_exists hNbMem
      have hDefOpMemBody : defOp ∈ nb.body := by
        rw [hNbBody, hDefBlkBody]
        exact List.mem_of_getElem? (List.mem_zipIdx_iff_getElem?.mp hDefOpMem)
      obtain ⟨i, hi⟩ := mem_indexed_exists hDefOpMemBody
      have hInRegIds : (r, blockBase norm j + instBase j nb i + off) ∈ regIds norm := by
        unfold regIds
        refine List.mem_flatMap.mpr ⟨(j, nb), hj, ?_⟩
        apply List.mem_append_right
        refine List.mem_flatMap.mpr ⟨(i, defOp), hi, ?_⟩
        exact List.mem_map.mpr ⟨(defId, off), hOff, by simp [hIdEq]⟩
      exact alist_lookup_isSome_of_mem hInRegIds
  -- Helper: every `LegacySSARead` used in a reachable block's terminator or instruction lowers via `emitRead`.
  have hReadTermOk : ∀ {blk : BIRBlock lang} {r : Sigma (LegacySSARead language.operands.Ty lang.literal)},
      blk ∈ blocks → r ∈ blk.ending.regReads →
      ∃ opnd, emitRead language norm r.2 = .ok opnd := by
    intro blk r hBlkMem hInReads
    obtain ⟨hBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hBlkMem
    rcases r with ⟨rty, read⟩
    cases read with
    | literal lit =>
      obtain ⟨val, hVal⟩ := decodeLiteralWord_some_of_ok ((hBlkSpec blk hBlkGraph).2.1 _ hInReads)
      exact ⟨.literal val, by simp [emitRead, hVal]⟩
    | value v =>
      have hInUses : (v.id, rty) ∈ (LegacyRegTerminator.ofBIR bir.sites.size blk.ending).regUses := by
        unfold LegacyRegTerminator.regUses
        apply List.mem_filterMap.mpr
        refine ⟨⟨rty, .value v⟩, ?_, rfl⟩
        cases hEnd : blk.ending with
        | jump e => rw [hEnd] at hInReads; exact hInReads
        | branch _ y n => rw [hEnd] at hInReads; exact hInReads
        | ret ov => cases ov <;> (rw [hEnd] at hInReads; exact hInReads)
        | trap _ => rw [hEnd] at hInReads; cases hInReads
      obtain ⟨slot, hSlot⟩ := hRegIdOfDom hBlkMem ((hBlkSpec blk hBlkGraph).2.2.1 _ hInUses)
      exact ⟨.local slot, by simp [emitRead, hSlot]⟩
  have hReadInstOk : ∀ {blk : BIRBlock lang} {op : LocatedOp (LegacySSAInst lang)} {idx : Nat}
      {r : Sigma (LegacySSARead language.operands.Ty lang.literal)},
      blk ∈ blocks → (op, idx) ∈ blk.body.zipIdx → r ∈ op.instruction.reads →
      ∃ opnd, emitRead language norm r.2 = .ok opnd := by
    intro blk op idx r hBlkMem hOp hInReads
    obtain ⟨hBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hBlkMem
    have hOpSpec := (hBlkSpec blk hBlkGraph).2.2.2 (op, idx) hOp
    rcases r with ⟨rty, read⟩
    cases read with
    | literal lit =>
      have hLocal := hOpSpec.1
      rw [legacyInstLocalOk_eq] at hLocal
      have hLitAll := List.all_eq_true.mp (Bool.and_eq_true_iff.mp hLocal).1
      obtain ⟨val, hVal⟩ := decodeLiteralWord_some_of_ok (hLitAll _ hInReads)
      exact ⟨.literal val, by simp [emitRead, hVal]⟩
    | value v =>
      have hInUses : (v.id, rty) ∈ op.instruction.regUses := by
        unfold LegacySSAInst.regUses
        cases hI : op.instruction with
        | destructure src _ =>
          rw [hI] at hInReads
          cases src with
          | register _ => exact List.mem_cons_of_mem _ (List.mem_filterMap.mpr ⟨⟨rty, .value v⟩, hInReads, rfl⟩)
          | materialized _ => exact List.mem_filterMap.mpr ⟨⟨rty, .value v⟩, hInReads, rfl⟩
        | _ =>
          rw [hI] at hInReads
          exact List.mem_filterMap.mpr ⟨⟨rty, .value v⟩, hInReads, rfl⟩
      obtain ⟨slot, hSlot⟩ := hRegIdOfDom hBlkMem (hOpSpec.2 _ hInUses)
      exact ⟨.local slot, by simp [emitRead, hSlot]⟩
  -- Characterize split edges back to their originating reachable block & edge.
  have hSplitOrigin : ∀ sp ∈ splits,
      ∃ blk ∈ blocks, ∃ edge ∈ blk.ending.successors,
        AList.lookup indices edge.target = some sp.targetIndex ∧ edge.arguments = sp.arguments := by
    have go : ∀ (xs : List (Nat × BIRBlock lang)) (nextIdx : Nat) (revAcc : List (SplitEdge lang)),
        (∀ x ∈ xs, x.2 ∈ blocks) →
        (∀ sp ∈ revAcc, ∃ blk ∈ blocks, ∃ edge ∈ blk.ending.successors,
          AList.lookup indices edge.target = some sp.targetIndex ∧ edge.arguments = sp.arguments) →
        ∀ sp ∈ collectSplitEdges.go offset blocks indices xs nextIdx revAcc,
          ∃ blk ∈ blocks, ∃ edge ∈ blk.ending.successors,
            AList.lookup indices edge.target = some sp.targetIndex ∧ edge.arguments = sp.arguments := by
      intro xs
      induction xs with
      | nil =>
        intro nextIdx revAcc _ hAcc sp hsp
        exact hAcc sp (List.mem_reverse.mp hsp)
      | cons pair rest ih =>
        intro nextIdx revAcc hXs hAcc sp hsp
        rcases pair with ⟨j, blk⟩
        have hBlkMem : blk ∈ blocks := hXs (j, blk) List.mem_cons_self
        have hRestMem : ∀ x ∈ rest, x.2 ∈ blocks := fun x hx => hXs x (List.mem_cons_of_mem _ hx)
        unfold collectSplitEdges.go at hsp
        cases hEnd : blk.ending with
        | jump _ | ret _ | trap _ =>
          rw [hEnd] at hsp
          exact ih nextIdx revAcc hRestMem hAcc sp hsp
        | branch test yes no =>
          rw [hEnd] at hsp
          dsimp only at hsp
          split at hsp
          · rename_i hCond
            have hTgtEq : yes.target = no.target := eq_of_beq (Bool.and_eq_true_iff.mp hCond).1
            cases hLk : AList.lookup indices yes.target with
            | none =>
              rw [hLk] at hsp
              exact ih nextIdx revAcc hRestMem hAcc sp hsp
            | some tgtIdx =>
              rw [hLk] at hsp
              apply ih (nextIdx + 1) _ hRestMem _ sp hsp
              intro sp' hsp'
              cases hsp' with
              | head =>
                refine ⟨blk, hBlkMem, no, by simp [hEnd, LegacyBIRTerm.successors], hTgtEq ▸ hLk, rfl⟩
              | tail _ htl => exact hAcc sp' htl
          · exact ih nextIdx revAcc hRestMem hAcc sp hsp
    exact go (indexed blocks) (offset + blocks.length) [] (fun _ hx => mem_indexed_left hx)
      (fun _ hm => nomatch hm)
  -- Lookup invertibility on `indices`: `AList.lookup indices tid = some idx` means `norm.blocks[idx]?`
  -- is the real block for `tid`.
  have hIndexTargetBlk : ∀ {tid : BlockId} {j : Nat} {nb : NormBlock lang},
      AList.lookup indices tid = some j → norm.blocks[j]? = some nb →
      ∃ tgtBlk ∈ blocks, tgtBlk.id = tid ∧ nb.params = tgtBlk.params := by
    intro tid j nb hLk hGet
    have hInIdx := alist_lookup_mem_local hLk
    unfold indices blockIndexTable at hInIdx
    obtain ⟨⟨k, tgtBlk⟩, hkMem, hkEq⟩ := List.mem_map.mp hInIdx
    have hTgtId : tgtBlk.id = tid := (Prod.mk.inj hkEq).1
    have hJEq : offset + k = j := (Prod.mk.inj hkEq).2
    have hTgtMem : tgtBlk ∈ blocks := mem_indexed_left hkMem
    have hkLt : k < blocks.length := getElem?_indexed_lt hkMem
    have hIdxLen : (indexed blocks).length = blocks.length := by
      have h := congrArg List.length (indexed_map_snd blocks)
      simpa only [List.length_map] using h
    obtain ⟨nb', hNb'Get, j', blk', hIdxGet, _, hNb'Params, _, _, _, _⟩ :=
      hRealSpec k (hIdxLen.symm ▸ hkLt)
    have hkGet : blocks[k]? = some tgtBlk := by
      have hGo : ∀ n (ys : List (BIRBlock lang)), (k, tgtBlk) ∈ Backend.Runtime.indexedFrom n ys →
          n ≤ k ∧ ys[k - n]? = some tgtBlk := by
        intro n ys hm
        induction ys generalizing n with
        | nil => cases hm
        | cons a rest ih =>
          simp only [Backend.Runtime.indexedFrom, List.mem_cons, Prod.mk.injEq] at hm
          rcases hm with ⟨rfl, rfl⟩ | htl
          · exact ⟨Nat.le_refl _, by simp⟩
          · obtain ⟨hle, hgt⟩ := ih (n + 1) htl
            have hPos : k - n = (k - (n + 1)) + 1 := by omega
            refine ⟨by omega, ?_⟩
            rw [hPos, List.getElem?_cons_succ]
            exact hgt
      simpa using (hGo 0 blocks hkMem).2
    rw [Backend.Runtime.getElem?_indexed, hkGet] at hIdxGet
    cases hIdxGet
    have hTrampLen : trampoline.length = offset := by
      unfold trampoline offset
      cases entryHasPreds <;> rfl
    have hNormGet : norm.blocks[j]? = some nb' := by
      show (trampoline ++ realBlocks ++ splitBlocks)[j]? = some nb'
      rw [← hJEq, List.append_assoc]
      rw [List.getElem?_append_right (by rw [hTrampLen]; omega)]
      rw [hTrampLen, Nat.add_sub_cancel_left]
      rw [List.getElem?_append_left (by rw [hRealLen, hIdxLen]; exact hkLt)]
      exact hNb'Get
    rw [hNormGet] at hGet
    cases Option.some.inj hGet
    exact ⟨tgtBlk, hTgtMem, hTgtId, hNb'Params⟩
  -- Every block in `norm.blocks` lowers cleanly via `emitBlock`!
  have hBlocksEmitOk : ∃ sBlocks,
      (indexed norm.blocks).mapM (emitBlock language norm) = .ok sBlocks := by
    apply list_mapM_except_ok
    intro pair hPair
    rcases pair with ⟨j, nb⟩
    have hJlt : j < norm.blocks.length := getElem?_indexed_lt hPair
    have hNbGet : norm.blocks[j]? = some nb := by
      have hGo : ∀ n (ys : List (NormBlock lang)), (j, nb) ∈ Backend.Runtime.indexedFrom n ys →
          n ≤ j ∧ ys[j - n]? = some nb := by
        intro n ys hm
        induction ys generalizing n with
        | nil => cases hm
        | cons a rest ih =>
          simp only [Backend.Runtime.indexedFrom, List.mem_cons, Prod.mk.injEq] at hm
          rcases hm with ⟨rfl, rfl⟩ | htl
          · exact ⟨Nat.le_refl _, by simp⟩
          · obtain ⟨hle, hgt⟩ := ih (n + 1) htl
            have hPos : j - n = (j - (n + 1)) + 1 := by omega
            refine ⟨by omega, ?_⟩
            rw [hPos, List.getElem?_cons_succ]
            exact hgt
      simpa using (hGo 0 norm.blocks hPair).2
    have hTrampLen : trampoline.length = offset := by
      unfold trampoline offset
      cases entryHasPreds <;> rfl
    have hIdxLen : (indexed blocks).length = blocks.length := by
      have h := congrArg List.length (indexed_map_snd blocks)
      simpa only [List.length_map] using h
    -- 1. Phis succeed
    have hPhisOk : ∃ phis,
        (if j == 0 then Except.ok []
         else (indexed nb.params).mapM fun p => emitPhi language norm j p.1) = .ok phis := by
      by_cases hj0 : j = 0
      · subst hj0; exact ⟨[], rfl⟩
      · have hjBne : (j == 0) = false := beq_false_of_ne hj0
        simp only [hjBne, Bool.false_eq_true, ↓reduceIte]
        apply list_mapM_except_ok
        intro pPair hPPair
        rcases pPair with ⟨k, p⟩
        have hkLt : k < nb.params.length := getElem?_indexed_lt hPPair
        unfold emitPhi
        have hArmsOk : ∃ arms,
            (incomingEdges norm j).mapM (fun (edgePair : Nat × PhiEdgeArg lang) => do
              let opnd ← match edgePair.2 with
                | .entryParam count =>
                  if k < count then Except.ok (Source.Operand.local k)
                  else Except.error (StageFailure.invalidInput invalidInputRule)
                | .reads args =>
                  match args[k]? with
                  | some ⟨_, read⟩ => emitRead language norm read
                  | none => Except.error (StageFailure.invalidInput invalidInputRule)
              return (edgePair.1, opnd)) = .ok arms := by
          apply list_mapM_except_ok
          intro edgePair hEdgePair
          rcases edgePair with ⟨predIdx, edgeArg⟩
          unfold incomingEdges at hEdgePair
          obtain ⟨⟨pIdx, pNb⟩, hPNbPair, hInEdgesTo⟩ := List.mem_flatMap.mp hEdgePair
          dsimp only at hInEdgesTo
          have hPNbMem : pNb ∈ norm.blocks := mem_indexed_left hPNbPair
          rcases List.mem_append.mp hPNbMem with hPre | hInSplit
          · rcases List.mem_append.mp hPre with hInTramp | hInReal
            · -- Pred is trampoline (`jumpEntryParams 1 paramCount`), so `j = 1` and `nb = entryBlk`!
              unfold trampoline at hInTramp
              cases hEP : entryHasPreds
              · rw [hEP] at hInTramp; cases hInTramp
              · rw [hEP] at hInTramp
                cases List.mem_singleton.mp hInTramp
                simp only [edgesTo] at hInEdgesTo
                split at hInEdgesTo
                · rename_i hTgt1
                  have hJ1 : j = 1 := (eq_of_beq hTgt1).symm
                  cases List.mem_singleton.mp hInEdgesTo
                  -- `nb` is `norm.blocks[1]` = `realBlocks[0]` = `foundEntry`, whose params length is `paramCount`!
                  have hReal0 : 0 < (indexed blocks).length := by
                    rw [hIdxLen]; simp [blocks]
                  obtain ⟨nb0, hNb0Get, _, blk0, hIdx0, _, hNb0Params, _, _, _, _⟩ := hRealSpec 0 hReal0
                  rw [Backend.Runtime.getElem?_indexed] at hIdx0
                  simp only [blocks, List.getElem?_cons_zero, Option.map_some, Option.some.injEq,
                    Prod.mk.injEq] at hIdx0
                  have hBlk0Eq : blk0 = foundEntry := hIdx0.2.symm
                  have hOff1 : offset = 1 := by simp [offset, hEP]
                  have hNorm1 : norm.blocks[1]? = some nb0 := by
                    show (trampoline ++ realBlocks ++ splitBlocks)[1]? = some nb0
                    rw [List.append_assoc, List.getElem?_append_right (by rw [hTrampLen, hOff1]; exact Nat.le_refl _)]
                    rw [hTrampLen, hOff1, Nat.sub_self]
                    rw [List.getElem?_append_left (by rw [hRealLen]; exact hReal0)]
                    exact hNb0Get
                  rw [hJ1, hNorm1] at hNbGet
                  cases Option.some.inj hNbGet
                  have hParamLen : nb.params.length = paramCount := by
                    rw [hNb0Params, hBlk0Eq]
                  have hkLtCount : k < paramCount := hParamLen ▸ hkLt
                  dsimp only
                  rw [ite_eq_left hkLtCount]
                  exact ⟨_, rfl⟩
                · cases hInEdgesTo
            · -- Pred is a real block in `realBlocks`
              obtain ⟨rk, hrkGet⟩ := List.mem_iff_getElem?.mp hInReal
              have hrkLt : rk < realBlocks.length := by
                rcases Nat.lt_or_ge rk realBlocks.length with h | h
                · exact h
                · rw [List.getElem?_eq_none h] at hrkGet; cases hrkGet
              obtain ⟨nbR, hNbRGet, jR, srcBlk, hIdxR, _, _, _, hNoJep, _, hTermEdgeSpec⟩ :=
                hRealSpec rk (hRealLen ▸ hrkLt)
              rw [hrkGet] at hNbRGet; cases Option.some.inj hNbRGet
              have hSrcMem : srcBlk ∈ blocks := mem_indexed_left (List.mem_of_getElem? hIdxR)
              obtain ⟨hSrcGraph, _⟩ := orderedReachable_mem_subset hOrd hSrcMem
              -- Extract `(j, args)` from `edgesTo j pIdx pNb.term`
              have hCaseArgs : ∃ args, edgeArg = .reads args ∧
                  (pNb.term = .jump j args ∨
                    ∃ test y ya n na, pNb.term = .branch test y ya n na ∧
                      ((j = y ∧ args = ya) ∨ (j = n ∧ args = na))) := by
                cases hPT : pNb.term with
                | ret _ | trap _ => rw [hPT] at hInEdgesTo; cases hInEdgesTo
                | jumpEntryParams t c => exact (hNoJep t c hPT).elim
                | jump t args =>
                  rw [hPT] at hInEdgesTo
                  simp only [edgesTo] at hInEdgesTo
                  split at hInEdgesTo
                  · rename_i heq
                    cases List.mem_singleton.mp hInEdgesTo
                    exact ⟨args, rfl, Or.inl (eq_of_beq heq ▸ rfl)⟩
                  · cases hInEdgesTo
                | branch test y ya n na =>
                  rw [hPT] at hInEdgesTo
                  simp only [edgesTo] at hInEdgesTo
                  rcases List.mem_append.mp hInEdgesTo with hY | hN
                  · split at hY
                    · rename_i heq
                      cases List.mem_singleton.mp hY
                      exact ⟨ya, rfl, Or.inr ⟨test, y, ya, n, na, rfl, Or.inl ⟨(eq_of_beq heq).symm, rfl⟩⟩⟩
                    · cases hY
                  · split at hN
                    · rename_i heq
                      cases List.mem_singleton.mp hN
                      exact ⟨na, rfl, Or.inr ⟨test, y, ya, n, na, rfl, Or.inr ⟨(eq_of_beq heq).symm, rfl⟩⟩⟩
                    · cases hN
              obtain ⟨args, hArgEq, hTermProp⟩ := hCaseArgs
              subst hArgEq
              rcases hTermEdgeSpec j args hTermProp with ⟨_, sp, hSpMem, _, hSpIdx⟩ | ⟨edge, hEdge, hLkTgt, hEdgeArgs⟩
              · -- Split target block has empty params, contradicting `k < nb.params.length`!
                exfalso
                have hSplitGe : offset + blocks.length ≤ sp.splitIndex := by
                  have go : ∀ (xs : List (Nat × BIRBlock lang)) (nxt : Nat) (acc : List (SplitEdge lang)),
                      (offset + blocks.length ≤ nxt) →
                      (∀ s ∈ acc, offset + blocks.length ≤ s.splitIndex) →
                      ∀ s ∈ collectSplitEdges.go offset blocks indices xs nxt acc,
                        offset + blocks.length ≤ s.splitIndex := by
                    intro xs
                    induction xs with
                    | nil => intro _ acc _ hA s hs; exact hA s (List.mem_reverse.mp hs)
                    | cons pr rst ih =>
                      intro nxt acc hN hA s hs
                      unfold collectSplitEdges.go at hs
                      cases hPrEnd : pr.2.ending with
                      | jump _ | ret _ | trap _ =>
                        rw [hPrEnd] at hs
                        exact ih nxt acc hN hA s hs
                      | branch _ y n =>
                        rw [hPrEnd] at hs
                        dsimp only at hs
                        split at hs
                        · cases hL : AList.lookup indices y.target with
                          | none => rw [hL] at hs; exact ih nxt acc hN hA s hs
                          | some ti =>
                            rw [hL] at hs
                            apply ih (nxt + 1) _ (by omega) _ s hs
                            intro s' hs'
                            cases hs' with
                            | head => exact hN
                            | tail _ htl => exact hA s' htl
                        · exact ih nxt acc hN hA s hs
                  exact go (indexed blocks) (offset + blocks.length) [] (Nat.le_refl _) (fun _ hm => nomatch hm) sp hSpMem
                have hNbSplit : nb ∈ splitBlocks := by
                  change (trampoline ++ realBlocks ++ splitBlocks)[j]? = some nb at hNbGet
                  rw [List.getElem?_append_right (by rw [List.length_append, hTrampLen, hRealLen, hIdxLen]; omega)] at hNbGet
                  exact List.mem_of_getElem? hNbGet
                obtain ⟨sp', _, hNbEq⟩ := List.mem_map.mp hNbSplit
                rw [← hNbEq] at hkLt
                cases hkLt
              · obtain ⟨tgtBlk, hTgtMem, hTgtId, hNbParams⟩ := hIndexTargetBlk hLkTgt hNbGet
                obtain ⟨tgtGraphBlk, hTgtGraph, hTgtGId, hArgTypes⟩ := (hBlkSpec srcBlk hSrcGraph).1 edge hEdge
                obtain ⟨hTgtBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hTgtMem
                have hSameTgt := block_eq_of_id_eq hNodesNodup hTgtGraph hTgtBlkGraph (hTgtGId.trans hTgtId.symm)
                subst hSameTgt
                have hLenEq : args.length = nb.params.length := by
                  rw [hNbParams, ← hEdgeArgs]
                  have h := congrArg List.length hArgTypes
                  simpa only [List.length_map] using h
                obtain ⟨⟨rty, read⟩, hGetArg, hArgMem⟩ := getElem?_some_of_lt (hLenEq.symm ▸ hkLt)
                have hInReads : (⟨rty, read⟩ : Sigma (LegacySSARead language.operands.Ty lang.literal)) ∈
                    srcBlk.ending.regReads := by
                  cases hSrcEnd : srcBlk.ending with
                  | jump e' =>
                    rw [hSrcEnd] at hEdge
                    cases List.mem_singleton.mp hEdge
                    simpa [LegacyBIRTerm.regReads, hEdgeArgs] using hArgMem
                  | branch _ y n =>
                    rw [hSrcEnd] at hEdge
                    simp only [LegacyBIRTerm.successors, List.mem_cons, List.not_mem_nil, or_false] at hEdge
                    rcases hEdge with hEq | hEq
                    · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_left _ (hEdgeArgs ▸ hArgMem))
                    · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_right _ (hEdgeArgs ▸ hArgMem))
                  | ret _ => rw [hSrcEnd] at hEdge; cases hEdge
                  | trap _ => rw [hSrcEnd] at hEdge; cases hEdge
                obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem hInReads
                dsimp only
                rw [hGetArg]
                dsimp only
                rw [hOpnd]
                exact ⟨_, rfl⟩
          · -- Pred is a synthetic split block in `splitBlocks`
            obtain ⟨sp, hSpMem, hPNbEq⟩ := List.mem_map.mp hInSplit
            rw [← hPNbEq] at hInEdgesTo
            simp only [edgesTo] at hInEdgesTo
            split at hInEdgesTo
            · rename_i hTgtEq
              have hJEq : sp.targetIndex = j := eq_of_beq hTgtEq
              cases List.mem_singleton.mp hInEdgesTo
              obtain ⟨srcBlk, hSrcMem, edge, hEdge, hLkTgt, hEdgeArgs⟩ := hSplitOrigin sp hSpMem
              obtain ⟨hSrcGraph, _⟩ := orderedReachable_mem_subset hOrd hSrcMem
              obtain ⟨tgtBlk, hTgtMem, hTgtId, hNbParams⟩ := hIndexTargetBlk (hJEq ▸ hLkTgt) hNbGet
              obtain ⟨tgtGraphBlk, hTgtGraph, hTgtGId, hArgTypes⟩ := (hBlkSpec srcBlk hSrcGraph).1 edge hEdge
              obtain ⟨hTgtBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hTgtMem
              have hSameTgt := block_eq_of_id_eq hNodesNodup hTgtGraph hTgtBlkGraph (hTgtGId.trans hTgtId.symm)
              subst hSameTgt
              have hLenEq : sp.arguments.length = nb.params.length := by
                rw [hNbParams, ← hEdgeArgs]
                have h := congrArg List.length hArgTypes
                simpa only [List.length_map] using h
              obtain ⟨⟨rty, read⟩, hGetArg, hArgMem⟩ := getElem?_some_of_lt (hLenEq.symm ▸ hkLt)
              have hInReads : (⟨rty, read⟩ : Sigma (LegacySSARead language.operands.Ty lang.literal)) ∈
                  srcBlk.ending.regReads := by
                cases hSrcEnd : srcBlk.ending with
                | jump e' =>
                  rw [hSrcEnd] at hEdge
                  cases List.mem_singleton.mp hEdge
                  simpa [LegacyBIRTerm.regReads, hEdgeArgs] using hArgMem
                | branch _ y n =>
                  rw [hSrcEnd] at hEdge
                  simp only [LegacyBIRTerm.successors, List.mem_cons, List.not_mem_nil, or_false] at hEdge
                  rcases hEdge with hEq | hEq
                  · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_left _ (hEdgeArgs ▸ hArgMem))
                  · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_right _ (hEdgeArgs ▸ hArgMem))
                | ret _ => rw [hSrcEnd] at hEdge; cases hEdge
                | trap _ => rw [hSrcEnd] at hEdge; cases hEdge
              obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem hInReads
              dsimp only
              rw [hGetArg]
              dsimp only
              rw [hOpnd]
              exact ⟨_, rfl⟩
            · cases hInEdgesTo
        obtain ⟨arms, hArms⟩ := hArmsOk
        dsimp only
        rw [hArms]
        exact ⟨_, rfl⟩
    -- 2. Body instructions and terminator succeed (by case on trampoline / real / split block)
    have hBodyTermOk :
        (∃ insts, (indexed nb.body).mapM (fun (pair : Nat × LocatedOp (LegacySSAInst lang)) =>
          emitInst language norm (blockBase norm j + instBase j nb pair.1) pair.2.instruction) = .ok insts) ∧
        (∃ term, emitTerm language norm nb.term = .ok term) := by
      have hNbMem : nb ∈ norm.blocks := mem_indexed_left hPair
      rcases List.mem_append.mp hNbMem with hPre | hInSplit
      · rcases List.mem_append.mp hPre with hInTramp | hInReal
        · unfold trampoline at hInTramp
          cases hEP : entryHasPreds
          · rw [hEP] at hInTramp; cases hInTramp
          · rw [hEP] at hInTramp
            cases List.mem_singleton.mp hInTramp
            exact ⟨⟨[], rfl⟩, ⟨.jump 1, rfl⟩⟩
        · obtain ⟨rk, hrkGet⟩ := List.mem_iff_getElem?.mp hInReal
          have hrkLt : rk < realBlocks.length := by
            rcases Nat.lt_or_ge rk realBlocks.length with h | h
            · exact h
            · rw [List.getElem?_eq_none h] at hrkGet; cases hrkGet
          obtain ⟨nbR, hNbRGet, _, srcBlk, hIdxR, _, _, hNbBody, _, hReadsProp, _⟩ :=
            hRealSpec rk (hRealLen ▸ hrkLt)
          rw [hrkGet] at hNbRGet; cases Option.some.inj hNbRGet
          have hSrcMem : srcBlk ∈ blocks := mem_indexed_left (List.mem_of_getElem? hIdxR)
          obtain ⟨hSrcGraph, hSrcReach⟩ := orderedReachable_mem_subset hOrd hSrcMem
          refine ⟨?_, ?_⟩
          · apply list_mapM_except_ok
            intro opPair hOpPair
            rcases opPair with ⟨i, op⟩
            have hOpMem : op ∈ srcBlk.body := hNbBody ▸ mem_indexed_left hOpPair
            obtain ⟨idx, hIdx⟩ := mem_zipIdx_of_mem hOpMem
            obtain ⟨_, hEmitInst⟩ := supported_lcb_inst_shape hBackend hFnMem hEntryReach hSrcGraph
              hSrcReach hIdx ((hBlkSpec srcBlk hSrcGraph).2.2.2 (op, idx) hIdx).1 hAllSup
            exact hEmitInst norm (blockBase norm j + instBase j nb i)
              (fun r hr => hReadInstOk hSrcMem hIdx hr)
          · cases hTerm : nb.term with
            | ret ov =>
              cases ov with
              | none => exact ⟨_, rfl⟩
              | some r =>
                obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem (hReadsProp r (by simp [hTerm]))
                unfold emitTerm
                simp only [hOpnd, bind, Except.bind, pure, Except.pure]
                exact ⟨_, rfl⟩
            | trap _ => exact ⟨_, rfl⟩
            | jump _ _ => exact ⟨_, rfl⟩
            | jumpEntryParams _ _ => exact ⟨_, rfl⟩
            | branch test y _ n _ =>
              obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem (hReadsProp ⟨lang.bool, test⟩ (by simp [hTerm]))
              unfold emitTerm
              simp only [hOpnd, bind, Except.bind, pure, Except.pure]
              exact ⟨_, rfl⟩
      · obtain ⟨sp, _, hNbEq⟩ := List.mem_map.mp hInSplit
        rw [← hNbEq]
        exact ⟨⟨[], rfl⟩, ⟨.jump sp.targetIndex, rfl⟩⟩
    obtain ⟨phis, hPhis⟩ := hPhisOk
    obtain ⟨⟨insts, hInsts⟩, ⟨term, hTerm⟩⟩ := hBodyTermOk
    unfold emitBlock
    dsimp only
    cases hJ0 : (j == 0)
    · rw [hJ0] at hPhis
      simp only [Bool.false_eq_true, ↓reduceIte] at hPhis ⊢
      rw [hPhis, hInsts, hTerm]
      exact ⟨_, rfl⟩
    · simp only [↓reduceIte]
      rw [hInsts, hTerm]
      exact ⟨_, rfl⟩
  obtain ⟨sBlocks, hSBlocks⟩ := hBlocksEmitOk
  have hAdaptOk : ∃ body, adaptGraph language graph = .ok body := by
    unfold adaptGraph
    simp only [hNormOk, bind, Except.bind]
    rw [hSBlocks]
    exact ⟨_, rfl⟩
  obtain ⟨body, hBody⟩ := hAdaptOk
  have hEmitOk : emitUnvalidated (language := language) bir = .ok
      { body := body, additionalJobs := buildAdditionalJobs bir,
        sites := bir.sites, runtimeInput := runtimeBytes diagnostics } := by
    unfold emitUnvalidated
    simp [hBackend, hCap, hLink, hSup, hDiag, hFnLook, hBody, bind, Except.bind, pure, Except.pure]
  exact ⟨_, hEmitOk⟩

/-- Universal refusal classification for `EmitLCB.emit` on any well-formed LCB `BIR`,
matching the first three branches of `Concrete.Interfaces.PassFunctions.emitEntry.refusal`
and the fourth branch up to the `LCBEncoding` conjunct (which P6b owns). -/
theorem emit_error_of_wf {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {failure : StageFailure}
    (hBackend : profile.backend = .lcb)
    (hWF : LegacyBIR.WF (language := language) bir)
    (hErr : emit (language := language) bir = .error failure) :
    (LCBInput.trapCapacity < bir.sites.size ∧
      failure = .resource (LCBInput.trapCapacityRefusal bir.sites.size)) ∨
    (¬ (LCBInput.trapCapacity < bir.sites.size) ∧
      bir.requiresLCBLinking = true ∧
      failure = .lcbLinkingUnavailable) ∨
    (¬ (LCBInput.trapCapacity < bir.sites.size) ∧
      bir.requiresLCBLinking = false ∧
      ∃ cause, legacyFirstUnsupported (language := language) bir = some cause ∧
        failure = .unsupportedFeature profile cause) ∨
    (¬ (LCBInput.trapCapacity < bir.sites.size) ∧
      bir.requiresLCBLinking = false ∧
      legacyFirstUnsupported (language := language) bir = none ∧
      ∃ reason output, emitUnvalidated (language := language) bir = .ok output ∧
        validateJobs output = .error reason ∧
        failure = .invalidLCBJob reason) := by
  by_cases hCap : LCBInput.trapCapacity < bir.sites.size
  · have hRef := emit_refusal_capacity (language := language) hBackend hCap
    rw [hRef] at hErr; cases Except.error.inj hErr
    exact Or.inl ⟨hCap, rfl⟩
  · cases hLink : bir.requiresLCBLinking with
    | true =>
      have hRef := emit_refusal_linking (language := language) hBackend hCap hLink
      rw [hRef] at hErr; cases Except.error.inj hErr
      exact Or.inr (Or.inl ⟨hCap, rfl, rfl⟩)
    | false =>
      cases hSup : legacyFirstUnsupported (language := language) bir with
      | some cause =>
        have hRef := emit_refusal_firstUnsupported (language := language) hBackend hCap hLink hSup
        rw [hRef] at hErr; cases Except.error.inj hErr
        exact Or.inr (Or.inr (Or.inl ⟨hCap, rfl, cause, rfl, rfl⟩))
      | none =>
        obtain ⟨output, hUnval⟩ := emitUnvalidated_ok_of_wf hBackend hWF hCap hLink hSup
        cases hVal : validateJobs output with
        | error reason =>
          have hRef := emit_refusal_invalidJob hUnval hVal
          rw [hRef] at hErr; cases Except.error.inj hErr
          exact Or.inr (Or.inr (Or.inr ⟨hCap, rfl, rfl, reason, output, hUnval, hVal, rfl⟩))
        | ok u =>
          cases u
          unfold emit at hErr
          simp [hUnval, hVal, Except.mapError, bind, Except.bind, pure, Except.pure] at hErr

namespace Final

private def termReads {Ty : Type} {lang : LoweringLanguage Ty} (ending :
    BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    List (Sigma (SSARead Ty lang.literal)) :=
  (RegTerminator.ofBIR 0 ending).reads

private theorem jumpSuccessors {Arg Cond : Type} (edge : CFGEdge Arg) :
    (BIRTerm.jump (Cond := Cond) edge).successors = [edge] := rfl

private theorem branchSuccessors {Arg Cond : Type} (test : Cond) (yes no : CFGEdge Arg) :
    (BIRTerm.branch test yes no).successors = [yes, no] := rfl

private theorem jumpReads {Ty : Type} {lang : LoweringLanguage Ty}
    (edge : CFGEdge (Sigma (SSARead Ty lang.literal))) :
    termReads (lang := lang) (.jump edge) = edge.arguments := rfl

private theorem branchReads {Ty : Type} {lang : LoweringLanguage Ty}
    (test : SSARead Ty lang.literal lang.bool) (yes no : CFGEdge (Sigma (SSARead Ty lang.literal))) :
    termReads (lang := lang) (.branch test yes no) =
      ⟨lang.bool, test⟩ :: (yes.arguments ++ no.arguments) := rfl

private theorem retReads {Ty : Type} {lang : LoweringLanguage Ty}
    (arg : Sigma (SSARead Ty lang.literal)) :
    termReads (lang := lang) (.ret (some arg)) = [arg] := rfl


private theorem operandFacts_ok {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {types : List language.operands.Ty}
    (args : Args (SSARead language.operands.Ty lang.literal) types)
    (locals : LocalTypes language.operands.Ty)
    (ok : (args.formationOperands SSARead.formationOperand).all
      (OperandFact.check language locals) = true) :
    ∀ r ∈ args.ssaReads, ssaReadLiteralOk language r = true := by
  induction args with
  | nil => intro _ h; cases h
  | cons arg args ih =>
    intro r hr
    obtain ⟨headOk, restOk⟩ := Bool.and_eq_true_iff.mp ok
    rcases List.mem_cons.mp hr with rfl | hRest
    · cases arg <;> exact headOk
    · exact ih restOk r hRest

private def opReads {Ty : Type} {lang : LoweringLanguage Ty} (op : SSAOp lang) :
    List (Sigma (SSARead Ty lang.literal)) :=
  match op with
  | .located _ inst => inst.reads
  | .synthetic _ _ => []

private theorem decodeLiteralWord_some_of_ok {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {ty : language.operands.Ty}
    {lit : Literal language.operands.Ty ty}
    (hOk : ssaReadLiteralOk language (lang := lang) ⟨ty, .literal lit⟩ = true) :
    ∃ val, decodeLiteralWord language lit = some val := by
  change (language.literal ty lit.encoding).isSome = true at hOk
  cases hl : language.literal ty lit.encoding with
  | none => rw [hl] at hOk; cases hOk
  | some v => exact ⟨_, by unfold decodeLiteralWord; rw [hl]; rfl⟩

private theorem mem_reachableBlocks_entry {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : BIRGraph lang} {entryBlk : BIRBlock lang}
    (hMem : entryBlk ∈ graph.blocks.toList) (hId : entryBlk.id = graph.entry) :
    graph.entry ∈ BIR.reachableBlocks graph := by
  unfold BIR.reachableBlocks
  rw [mem_reachGraph_iff]
  exact .refl (List.mem_map.mpr ⟨entryBlk, hMem, hId⟩) (by intro h; cases h)

private theorem mem_reachableBlocks_succ {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : BIRGraph lang} {blk tgt : BIRBlock lang} {edge : CFGEdge (Sigma (SSARead Ty lang.literal))}
    (hReach : blk.id ∈ BIR.reachableBlocks graph)
    (hBlk : blk ∈ graph.blocks.toList) (hEdge : edge ∈ blk.ending.successors)
    (hTgt : tgt ∈ graph.blocks.toList) (hTgtId : tgt.id = edge.target) :
    edge.target ∈ BIR.reachableBlocks graph := by
  unfold BIR.reachableBlocks at hReach ⊢
  rw [mem_reachGraph_iff] at hReach ⊢
  refine .snoc hReach ?_ (List.mem_map.mpr ⟨tgt, hTgt, hTgtId⟩) (by intro h; cases h)
  exact List.mem_flatMap.mpr ⟨blk, hBlk, List.mem_map.mpr ⟨edge, hEdge, rfl⟩⟩

private theorem mem_reachableFunctions_entry {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {bir : BIR lang profile}
    (hEntry : bir.entry ∈ List.map Prod.fst bir.functions) :
    bir.entry ∈ bir.reachableFunctions := by
  unfold BIR.reachableFunctions
  rw [mem_reachGraph_iff]
  exact .refl hEntry (by intro h; cases h)

private theorem block_eq_of_id_eq {Ty : Type} {lang : LoweringLanguage Ty}
    {xs : List (BIRBlock lang)} (hnd : (xs.map Block.id).Nodup)
    {b₁ b₂ : BIRBlock lang} (h₁ : b₁ ∈ xs) (h₂ : b₂ ∈ xs) (hid : b₁.id = b₂.id) :
    b₁ = b₂ := by
  induction xs with
  | nil => cases h₁
  | cons a rest ih =>
    rw [List.map_cons, List.nodup_cons] at hnd
    cases h₁ with
    | head =>
      cases h₂ with
      | head => rfl
      | tail _ h2t => exact absurd (hid ▸ List.mem_map.mpr ⟨b₂, h2t, rfl⟩) hnd.1
    | tail _ h1t =>
      cases h₂ with
      | head => exact absurd (hid.symm ▸ List.mem_map.mpr ⟨b₁, h1t, rfl⟩) hnd.1
      | tail _ h2t => exact ih hnd.2 h1t h2t

private theorem block_in_orderedReachable {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : BIRGraph lang} {blocks : List (BIRBlock lang)}
    (hOrd : orderedReachableBlocks graph = some blocks)
    (hNodup : (graph.blocks.toList.map Block.id).Nodup)
    {blk : BIRBlock lang} (hBlk : blk ∈ graph.blocks.toList)
    (hReach : blk.id ∈ BIR.reachableBlocks graph) :
    blk ∈ blocks := by
  unfold orderedReachableBlocks at hOrd
  cases hFind : graph.blocks.toList.find? (·.id == graph.entry) with
  | none => rw [hFind] at hOrd; cases hOrd
  | some entryBlk =>
    rw [hFind] at hOrd
    cases Option.some.inj hOrd
    by_cases hEq : blk.id = graph.entry
    · have hEntryMem : entryBlk ∈ graph.blocks.toList := List.mem_of_find?_eq_some hFind
      have hEntryId : entryBlk.id = graph.entry := eq_of_beq (by simpa using List.find?_some hFind)
      have hBlkEq := block_eq_of_id_eq hNodup hBlk hEntryMem (hEq.trans hEntryId.symm)
      subst hBlkEq
      exact List.mem_cons_self
    · apply List.mem_cons_of_mem
      exact List.mem_filter.mpr ⟨hBlk, by
        simp only [Bool.and_eq_true, bne_iff_ne, ne_eq, List.contains_eq_mem, decide_eq_true_eq]
        exact ⟨hEq, hReach⟩⟩

private theorem orderedReachable_mem_subset {Ty : Type} {lang : LoweringLanguage Ty}
    {graph : BIRGraph lang} {blocks : List (BIRBlock lang)}
    (hOrd : orderedReachableBlocks graph = some blocks)
    {blk : BIRBlock lang} (hBlk : blk ∈ blocks) :
    blk ∈ graph.blocks.toList ∧ blk.id ∈ BIR.reachableBlocks graph := by
  unfold orderedReachableBlocks at hOrd
  cases hFind : graph.blocks.toList.find? (·.id == graph.entry) with
  | none => rw [hFind] at hOrd; cases hOrd
  | some entryBlk =>
    rw [hFind] at hOrd
    cases Option.some.inj hOrd
    cases hBlk with
    | head =>
      have hMem := List.mem_of_find?_eq_some hFind
      have hId : blk.id = graph.entry := eq_of_beq (by simpa using List.find?_some hFind)
      exact ⟨hMem, hId ▸ mem_reachableBlocks_entry hMem hId⟩
    | tail _ hTail =>
      have hf := List.mem_filter.mp hTail
      simp only [Bool.and_eq_true, bne_iff_ne, List.contains_eq_mem, decide_eq_true_eq] at hf
      exact ⟨hf.1, hf.2.2⟩

/-- Classification of any reachable instruction when `firstUnsupported = none` on an LCB profile:
it is `.read`, `.arithmetic` (plain/wrapping add/sub/mul on an `inWordProfile` integer type),
or `.addWithOverflow` on an `inWordProfile` integer type. -/
private theorem supported_lcb_inst_shape {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {fn : FnId} {locals : LocalTypes language.operands.Ty}
    {graph : BIRGraph lang} {blk : BIRBlock lang} {op : SSAOp lang} {idx : Nat}
    (hBackend : profile.backend = .lcb)
    (hFn : (fn, locals, graph) ∈ bir.functions)
    (hEntryReach : fn ∈ bir.reachableFunctions)
    (hBlk : blk ∈ graph.blocks.toList)
    (hBlkReach : blk.id ∈ BIR.reachableBlocks graph)
    (hOp : (op, idx) ∈ blk.body.zipIdx)
    (hLocal : ssaOpLocalOk language bir.declarations profile.memoryTarget bir.signatures locals op = true)
    (hSup : firstUnsupported (language := language) bir = none) :
    (∀ id ty, (id, ty) ∈ op.defs → ∃ off, (id, off) ∈ instDefs op) ∧
    (∀ norm base,
      (∀ r ∈ opReads op, ∃ opnd, emitRead language norm r.2 = .ok opnd) →
      ∃ insts, emitInst language norm base op = .ok insts) := by
  have hPolicyLcb : profile.policyProfile.backend = .lcb := by
    unfold Profile.policyProfile
    cases hb : profile.backend
    · rw [hb] at hBackend; cases hBackend
    · rfl
  have storage := firstUnsupported_collapseStorageReady hSup _ hFn _ hBlk _
    (by simpa using (List.mem_map.mpr ⟨(op, idx), hOp, rfl⟩ : op ∈ blk.body.zipIdx.map Prod.fst))
  obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms storage
  have hReach : (bir.reachableFunctions.contains fn && (BIR.reachableBlocks graph).contains blk.id) = true := by
    simpa only [Bool.and_eq_true, List.contains_eq_mem, decide_eq_true_eq] using And.intro hEntryReach hBlkReach
  let pos := FeaturePosition.instruction blk.id idx
  have supported : ∀ (cause : FeatureCause profile), cause ∈ (match inst with
    | .op (opcode := code) (ty := ty) _ _ _ _ addresses =>
      (if addresses.isEmpty then [FeatureCause.unsupportedStorage .registerOnly fn pos]
       else [FeatureCause.unsupportedStorage .addressOperand fn pos]) ++
      [FeatureCause.unsupportedOperation (Operator.policyOperation code) fn pos] ++
      (match language.scalarType ty with | some (.int t) => [FeatureCause.unsupportedWidth t fn pos] | _ => [])
    | .addWithOverflow t _ _ _ _ =>
      [FeatureCause.unsupportedOperation .addWithOverflow fn pos, FeatureCause.unsupportedWidth t fn pos]
    | .beginLifetime _ => [FeatureCause.unsupportedStorage .beginLifetime fn pos]
    | .endLifetime _ => [FeatureCause.unsupportedStorage .endLifetime fn pos]
    | .destructure src _ =>
      [FeatureCause.unsupportedStorage (match src with
        | .register _ => .destructureRegister
        | .materialized _ => .destructureMaterialized) fn pos]
    | .call callee _ _ _ =>
      [FeatureCause.unsupportedCall (if (AList.lookup bir.functions callee).isSome then
        .reachableInternalCall else .foreignCall) (some callee) fn pos]
    | _ => []) → BackendPolicy.FeatureSupported profile.policyProfile cause.feature := by
    intro cause hc
    have mem : cause ∈ bir.featureCandidates (language := language) := by
      unfold BIR.featureCandidates
      refine List.mem_flatMap.mpr ⟨(fn, locals, graph), hFn, ?_⟩
      apply List.mem_append_right
      refine List.mem_flatMap.mpr ⟨blk, hBlk, ?_⟩
      apply List.mem_append_left
      apply List.mem_append_right
      refine List.mem_flatMap.mpr ⟨((.located origin inst), idx), hOp, ?_⟩
      apply List.mem_append_right
      cases inst with
      | op =>
        rcases List.mem_append.mp hc with hOp | hWidth
        · exact List.mem_append_left _ hOp
        · exact List.mem_append_right _ (List.mem_append_left _ (List.mem_append_left _ hWidth))
      | addWithOverflow _ _ _ _ _ => exact hc
      | destructure src _ => cases src <;> exact List.mem_cons.mpr (.inl (List.mem_singleton.mp hc))
      | call callee _ _ _ =>
        dsimp only
        rw [hReach]
        exact List.mem_cons.mpr (.inl (List.mem_singleton.mp hc))
      | beginLifetime _ | endLifetime _ => exact hc
      | assign _ _ => cases hc
    have good := List.find?_eq_none.mp hSup cause mem
    exact (BackendPolicy.supportsFeature_eq_true_iff _ _).mp (by simpa using good)
  have hWidthProf : ∀ {t : IntTy},
      BackendPolicy.FeatureSupported profile.policyProfile (.intWidth t) → inWordProfile t = true := by
    intro t ht
    unfold BackendPolicy.FeatureSupported BackendPolicy.IntWidthSupported
      BackendPolicy.supportsIntWidth at ht
    dsimp only at ht
    rw [hPolicyLcb] at ht
    exact ht
  cases inst with
  | op dst fop args checks addresses =>
    rename_i opcode types ty
    cases dst with
    | place => cases regs _ List.mem_cons_self
    | reg dst =>
      have checksClear : checks.all (·.disposition != .residual) = true :=
        (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp hLocal).1).1
      have facts := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp hLocal).1).2
      have hSig := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp facts).2).1
      have hOpSup := supported (.unsupportedOperation (Operator.policyOperation opcode) fn pos)
        (by simp)
      have hAddrEmpty : addresses.isEmpty = true := by
        cases hAe : addresses.isEmpty
        · have hBad := supported (.unsupportedStorage .addressOperand fn pos)
            (by simp [hAe])
          cases hBad
        · rfl
      cases opcode with
      | read =>
        refine ⟨?_, ?_⟩
        · intro id _ hid
          cases List.mem_singleton.mp hid
          exact ⟨0, List.mem_cons_self⟩
        · intro norm base hReads
          simp only [opcodeSignatureOk, Bool.and_eq_true] at hSig
          cases types with
          | nil => simp [hAddrEmpty] at hSig
          | cons t0 rest =>
            cases rest with
            | nil =>
              cases args with
              | cons arg restArgs =>
                cases restArgs with
                | nil =>
                  obtain ⟨arg', hArg⟩ := hReads ⟨t0, arg⟩ List.mem_cons_self
                  unfold emitInst
                  simp only [hAddrEmpty, checksClear, Bool.not_true, Bool.false_or, hArg,
                    bind, Except.bind, pure, Except.pure]
                  exact ⟨_, rfl⟩
            | cons _ _ => simp [hAddrEmpty] at hSig
      | arithmetic mOp =>
        have hWrap : ∃ wOp, wrapOpOfMachineOp mOp = some wOp := by
          cases mOp with
          | plain ao =>
            cases ao with
            | add => exact ⟨.add, rfl⟩
            | sub => exact ⟨.sub, rfl⟩
            | mul => exact ⟨.mul, rfl⟩
            | div | rem | shl | shr => cases hOpSup
          | wrapping wo =>
            cases wo with
            | add => exact ⟨.add, rfl⟩
            | sub => exact ⟨.sub, rfl⟩
            | mul => exact ⟨.mul, rfl⟩
          | saturating _ => cases hOpSup
        obtain ⟨wOp, hWOp⟩ := hWrap
        refine ⟨?_, ?_⟩
        · intro id _ hid
          cases List.mem_singleton.mp hid
          exact ⟨3, List.mem_cons_self⟩
        · intro norm base hReads
          simp only [opcodeSignatureOk, Bool.and_eq_true] at hSig
          cases types with
          | nil => simp [hAddrEmpty] at hSig
          | cons t0 rest =>
            cases rest with
            | nil => simp [hAddrEmpty] at hSig
            | cons t1 rest2 =>
              cases rest2 with
              | nil =>
                have hIsInt : isIntType language ty = true := by
                  simp [hAddrEmpty] at hSig
                  exact hSig.2.1.1
                cases hSc : language.scalarType ty with
                | none => simp [isIntType, hSc] at hIsInt
                | some ct =>
                  cases ct with
                  | int t =>
                    have htSup : BackendPolicy.FeatureSupported profile.policyProfile (.intWidth t) :=
                      supported (.unsupportedWidth t fn pos) (by
                        simp only [hSc, List.mem_append, List.mem_cons, List.not_mem_nil, or_false]
                        exact Or.inr trivial)
                    have htProf := hWidthProf htSup
                    cases args with
                    | cons lhs r1 =>
                      cases r1 with
                      | cons rhs r2 =>
                        cases r2 with
                        | nil =>
                          obtain ⟨lhs', hLhs⟩ := hReads ⟨t0, lhs⟩ List.mem_cons_self
                          obtain ⟨rhs', hRhs⟩ := hReads ⟨t1, rhs⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
                          unfold emitInst
                          simp only [hAddrEmpty, checksClear, Bool.not_true, Bool.false_or,
                            hWOp, hSc, htProf, hLhs, hRhs, bind, Except.bind, pure, Except.pure]
                          exact ⟨_, rfl⟩
                  | bool | char | unit => simp [isIntType, hSc] at hIsInt
              | cons _ _ => simp [hAddrEmpty] at hSig
      | named _ => cases hOpSup
  | addWithOverflow t dst flag lhs rhs =>
    have hd := regs _ List.mem_cons_self
    have hf := regs _ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> try cases hd <;> try cases hf
    rename_i dst flag
    have htProf := hWidthProf (supported (.unsupportedWidth t fn pos)
      (List.mem_cons_of_mem _ List.mem_cons_self))
    refine ⟨?_, ?_⟩
    · intro id _ hid
      change (id, _) ∈ [(dst.id, lang.intTy t), (flag.id, lang.bool)] at hid
      simp only [List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at hid
      rcases hid with ⟨rfl, _⟩ | ⟨rfl, _⟩
      · exact ⟨3, List.mem_cons_self⟩
      · exact ⟨5, List.mem_cons_of_mem _ List.mem_cons_self⟩
    · intro norm base hReads
      obtain ⟨lhs', hLhs⟩ := hReads ⟨lang.intTy t, lhs⟩ List.mem_cons_self
      obtain ⟨rhs', hRhs⟩ := hReads ⟨lang.intTy t, rhs⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
      unfold emitInst
      simp only [htProf, Bool.not_true, Bool.false_eq_true, ↓reduceIte, hLhs, hRhs,
        bind, Except.bind, pure, Except.pure]
      exact ⟨_, rfl⟩
  | assign _ _ => cases storage
  | beginLifetime _ => cases supported (.unsupportedStorage .beginLifetime fn pos) List.mem_cons_self
  | endLifetime _ => cases supported (.unsupportedStorage .endLifetime fn pos) List.mem_cons_self
  | destructure src _ =>
    cases src with
    | register _ => cases supported (.unsupportedStorage .destructureRegister fn pos) List.mem_cons_self
    | materialized _ => cases supported (.unsupportedStorage .destructureMaterialized fn pos) List.mem_cons_self
  | call callee _ _ _ =>
    cases hc : (AList.lookup bir.functions callee).isSome
    · cases supported (.unsupportedCall .foreignCall (some callee) fn pos) (by simp [hc])
    · cases supported (.unsupportedCall .reachableInternalCall (some callee) fn pos) (by simp [hc])

/-- Universal totality theorem for `EmitLCB.emitBIRUnvalidated`: every well-formed final BIR
within trap capacity, without reachable calls, and with `firstUnsupported = none`
produces a source function and additional jobs. -/
theorem emitBIRUnvalidated_ok_of_wf {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile}
    (hBackend : profile.backend = .lcb)
    (hWF : BIR.WF (language := language) bir)
    (hCap : ¬ (LCBInput.trapCapacity < bir.sites.size))
    (hLink : bir.requiresLCBLinking = false)
    (hSup : firstUnsupported (language := language) bir = none) :
    ∃ output, emitBIRUnvalidated (language := language) bir = .ok output := by
  obtain ⟨diagnostics, hDiag⟩ := list_mapM_option_some (f := fun site : TrapEntry => site.diagnosticLine bir.project)
    (fun site hs => by
      obtain ⟨span, hSpan⟩ := hWF.2.2.2.2.1 site hs
      obtain ⟨file, _, hSite⟩ := runtimeSite_of_binds hSpan
      exact ⟨renderTrapLine site.kind ⟨site.origin.operation, ⟨file.path.render.text, site.origin.lexical.line, site.origin.lexical.col⟩⟩,
        by simp [TrapEntry.diagnosticLine, hSite]⟩)
  have hEntry : (AList.lookup bir.functions bir.entry).isSome = true := by
    have h := hWF.1.2.2.2.2.2.1
    change (AList.lookup (RegisterIR.bir bir).normalize.functions bir.entry).isSome = true at h
    cases hLookup : AList.lookup (RegisterIR.bir bir).normalize.functions bir.entry with
    | none => rw [hLookup] at h; cases h
    | some value =>
      have member := alist_lookup_mem_local hLookup
      simp only [RegisterIR.normalize] at member
      obtain ⟨entry, hm, eq⟩ := List.mem_map.mp member
      have same : entry.1 = bir.entry := congrArg Prod.fst eq
      obtain ⟨fn, value⟩ := entry
      change fn = bir.entry at same
      subst fn
      obtain ⟨result, hr⟩ := alist_lookup_isSome_of_mem hm
      simp [hr]
  obtain ⟨⟨locals, graph⟩, hFnLook⟩ := Option.isSome_iff_exists.mp hEntry
  have hFnMem : (bir.entry, locals, graph) ∈ bir.functions := alist_lookup_mem_local hFnLook
  let normGraphCfg : NormalizedCFG lang :=
    ⟨graph.entry, graph.blocks.toList.map fun b =>
      ⟨b.id, b.params, b.body, RegTerminator.ofBIR bir.sites.size b.ending, b.boundaryOrigins⟩⟩
  have hNormMem : (bir.entry, locals, normGraphCfg) ∈ (RegisterIR.bir bir).normalize.functions := by
    unfold RegisterIR.normalize
    exact List.mem_map.mpr ⟨(bir.entry, locals, graph), hFnMem, rfl⟩
  have hFnFormed := hWF.1.2.2.2.2.2.2.2.2.2.2 _ hNormMem
  have hNodesNodup : (graph.blocks.toList.map Block.id).Nodup := by
    have hnd := hFnFormed.2.2.1
    rw [List.map_map] at hnd
    exact hnd
  obtain ⟨sig, _, ⟨normEntry, hNormEntryMem, hNormEntryId, _⟩, _, _, hNormBlks⟩ := hFnFormed.2.2.2
  obtain ⟨entryBlk, hEntryBlkMem, hEntryBlkEq⟩ := List.mem_map.mp hNormEntryMem
  have hEntryId : entryBlk.id = graph.entry := (congrArg Block.id hEntryBlkEq).trans hNormEntryId
  obtain ⟨foundEntry, hFindEntry, _, _⟩ :=
    find?_some_of_mem (p := (·.id == graph.entry)) ⟨entryBlk, hEntryBlkMem, beq_iff_eq.mpr hEntryId⟩
  let blocks := foundEntry :: (graph.blocks.toList.filter fun blk =>
    blk.id != graph.entry && (BIR.reachableBlocks graph).contains blk.id)
  have hOrd : orderedReachableBlocks graph = some blocks := by
    simp [orderedReachableBlocks, hFindEntry, blocks]
  have hNormNodesEq : normGraphCfg.blocks.map Block.id = graph.blocks.toList.map Block.id := by
    simp [normGraphCfg, List.map_map]
  have hNormEdgesEq :
      (normGraphCfg.blocks.flatMap fun blk => blk.ending.successors.map fun edge => (blk.id, edge.target)) =
      (graph.blocks.toList.flatMap fun blk => blk.ending.successors.map fun edge => (blk.id, edge.target)) := by
    simp only [normGraphCfg, List.flatMap_map]
    congr 1
    funext blk
    cases blk.ending with
    | trap slot =>
      change ((if slot.index < bir.sites.size then RegTerminator.trapOk else
        RegTerminator.invalid) : RegTerminator lang).successors.map _ = []
      split <;> rfl
    | jump _ | branch _ _ _ | ret _ => rfl
  let defs := registerFunctionDefTable normGraphCfg
  let gNodes := graph.blocks.toList.map Block.id
  let gEdges := graph.blocks.toList.flatMap fun blk => blk.ending.successors.map fun edge => (blk.id, edge.target)
  have hBlkSpec : ∀ blk ∈ graph.blocks.toList,
      (∀ edge ∈ blk.ending.successors,
        ∃ tgt ∈ graph.blocks.toList, tgt.id = edge.target ∧
          edge.arguments.map Sigma.fst = tgt.params.map Sigma.fst) ∧
      (∀ r ∈ termReads blk.ending, ssaReadLiteralOk language r = true) ∧
      (∀ use ∈ (RegTerminator.ofBIR bir.sites.size blk.ending).regUses,
        ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
          defSite.DominatesUse gNodes gEdges graph.entry ⟨blk.id, .term⟩) ∧
      (∀ pair ∈ blk.body.zipIdx,
        ssaOpLocalOk language bir.declarations profile.memoryTarget bir.signatures locals pair.1 = true ∧
        ∀ use ∈ pair.1.regUses,
          ∃ defSite, AList.lookup defs use.1 = some (use.2, defSite) ∧
            defSite.DominatesUse gNodes gEdges graph.entry ⟨blk.id, .inst pair.2⟩) := by
    intro blk hBlk
    have hnb : (⟨blk.id, blk.params, blk.body, RegTerminator.ofBIR bir.sites.size blk.ending,
        blk.boundaryOrigins⟩ : Block _ _ (RegTerminator lang)) ∈ normGraphCfg.blocks :=
      List.mem_map.mpr ⟨blk, hBlk, rfl⟩
    obtain ⟨hSucc, _, hTermReads, hTermUses, hBody⟩ := hNormBlks _ hnb
    refine ⟨?_, ?_, ?_, ?_⟩
    · intro edge hEdge
      have hEdgeNorm : edge ∈ (RegTerminator.ofBIR bir.sites.size blk.ending).successors := by
        cases hEnd : blk.ending with
        | jump e => rw [hEnd] at hEdge; exact hEdge
        | branch _ y n => rw [hEnd] at hEdge; exact hEdge
        | ret _ => rw [hEnd] at hEdge; cases hEdge
        | trap _ => rw [hEnd] at hEdge; cases hEdge
      obtain ⟨ntgt, hntgt, hntgtId, hntgtArgs⟩ := hSucc edge hEdgeNorm
      obtain ⟨tgt, hTgtMem, hTgtEq⟩ := List.mem_map.mp hntgt
      refine ⟨tgt, hTgtMem, (congrArg Block.id hTgtEq).trans hntgtId, ?_⟩
      exact hntgtArgs.trans (congrArg (List.map Sigma.fst) (congrArg Block.params hTgtEq).symm)
    · intro r hr
      have hrNorm : r ∈ (RegTerminator.ofBIR bir.sites.size blk.ending).reads := by
        cases hEnd : blk.ending with
        | jump e => rw [hEnd] at hr; exact hr
        | branch _ y n => rw [hEnd] at hr; exact hr
        | ret v => cases v <;> (rw [hEnd] at hr; exact hr)
        | trap _ => rw [hEnd] at hr; cases hr
      exact hTermReads r hrNorm
    · intro use huse
      obtain ⟨defSite, hLook, hDom⟩ := hTermUses use huse
      rw [hNormNodesEq, hNormEdgesEq] at hDom
      exact ⟨defSite, hLook, hDom⟩
    · intro pair hPair
      obtain ⟨hLoc, hUses⟩ := hBody pair hPair
      refine ⟨hLoc, fun use huse => ?_⟩
      obtain ⟨defSite, hLook, hDom⟩ := hUses use huse
      rw [hNormNodesEq, hNormEdgesEq] at hDom
      exact ⟨defSite, hLook, hDom⟩
  have hEntryReach := mem_reachableFunctions_entry (List.mem_map.mpr ⟨_, hFnMem, rfl⟩)
  let paramCount := match blocks with | entryBlk :: _ => entryBlk.params.length | [] => 0
  let entryHasPreds := hasIncomingEdge blocks graph.entry
  let offset := if entryHasPreds then 1 else 0
  let indices := blockIndexTable offset blocks
  let splits := collectSplitEdges offset blocks indices
  have hIndexOfMem : ∀ blk ∈ blocks, ∃ idx, AList.lookup indices blk.id = some idx := by
    intro blk hBlk
    obtain ⟨n, hn⟩ := mem_indexed_exists hBlk
    exact alist_lookup_isSome_of_mem (List.mem_map.mpr ⟨(n, blk), hn, rfl⟩)
  have hSuccIndex : ∀ blk ∈ blocks, ∀ edge ∈ blk.ending.successors,
      ∃ idx, AList.lookup indices edge.target = some idx := by
    intro blk hBlk edge hEdge
    obtain ⟨hBlkGraph, hBlkReach⟩ := orderedReachable_mem_subset hOrd hBlk
    obtain ⟨tgt, hTgtGraph, hTgtId, _⟩ := (hBlkSpec blk hBlkGraph).1 edge hEdge
    have hTgtReach := mem_reachableBlocks_succ hBlkReach hBlkGraph hEdge hTgtGraph hTgtId
    have hTgtMem := block_in_orderedReachable hOrd hNodesNodup hTgtGraph (hTgtId.symm ▸ hTgtReach)
    rw [← hTgtId]
    exact hIndexOfMem tgt hTgtMem
  -- Show `normalizeGraph graph` succeeds and characterize every normalized block and incoming edge.
  have hRealBlocksOk : ∃ realBlocks,
      (indexed blocks).mapM (normalizeBlock offset indices splits) = .ok realBlocks := by
    apply list_mapM_except_ok
    intro pair hPair
    rcases pair with ⟨j, blk⟩
    have hBlkMem : blk ∈ blocks := mem_indexed_left hPair
    unfold normalizeBlock normalizeTerm
    cases hEnd : blk.ending with
    | ret v => exact ⟨_, rfl⟩
    | trap slot => exact ⟨_, rfl⟩
    | jump edge =>
      obtain ⟨tgtIdx, hTgt⟩ := hSuccIndex blk hBlkMem edge (by simp [hEnd, jumpSuccessors])
      dsimp only
      rw [hTgt]
      exact ⟨_, rfl⟩
    | branch test yes no =>
      obtain ⟨yesIdx, hYes⟩ := hSuccIndex blk hBlkMem yes (by simp [hEnd, branchSuccessors])
      obtain ⟨noIdx, hNo⟩ := hSuccIndex blk hBlkMem no (by simp [hEnd, branchSuccessors])
      dsimp only
      rw [hYes, hNo]
      cases splits.find? (·.predIndex == offset + j) <;> exact ⟨_, rfl⟩
  obtain ⟨realBlocks, hRealBlocks⟩ := hRealBlocksOk
  let splitBlocks : List (NormBlock lang) := splits.map fun sp =>
    { sourceId := none, params := [], body := [], term := .jump sp.targetIndex sp.arguments }
  let trampoline : List (NormBlock lang) :=
    if entryHasPreds then
      [{ sourceId := none, params := [], body := [], term := .jumpEntryParams 1 paramCount }]
    else []
  let norm : NormGraph lang :=
    { paramCount, entryHasPreds, blocks := trampoline ++ realBlocks ++ splitBlocks }
  have hNormOk : normalizeGraph graph = .ok norm := by
    unfold normalizeGraph
    simp only [hOrd]
    rw [hRealBlocks]
    rfl
  -- Correspondence between `blocks` and `realBlocks`: every `blk ∈ blocks` appears in `realBlocks`
  -- with the exact same `params` and `body`, and at index `offset + j` in `norm.blocks`.
  have hMapM_elem : ∀ (xs : List (Nat × BIRBlock lang)) (ys : List (NormBlock lang)),
      xs.mapM (normalizeBlock offset indices splits) = .ok ys →
      ys.length = xs.length ∧
      (∀ k, k < xs.length →
        ∃ (nb : NormBlock lang), ys[k]? = some nb ∧
          ∃ (j : Nat) (blk : BIRBlock lang), xs[k]? = some (j, blk) ∧
            nb.sourceId = some blk.id ∧ nb.params = blk.params ∧ nb.body = blk.body ∧
            (∀ t c, nb.term ≠ .jumpEntryParams t c) ∧
            (∀ r, (match nb.term with
              | .ret (some r') => r = r'
              | .jump _ args => r ∈ args
              | .branch test _ yArgs _ nArgs => r = ⟨lang.bool, test⟩ ∨ r ∈ yArgs ∨ r ∈ nArgs
              | _ => False) → r ∈ termReads blk.ending) ∧
            (∀ tgt args, (nb.term = .jump tgt args ∨
                ∃ test y ya n na, nb.term = .branch test y ya n na ∧
                  ((tgt = y ∧ args = ya) ∨ (tgt = n ∧ args = na))) →
              (args = [] ∧ ∃ sp ∈ splits, sp.predIndex = offset + j ∧ sp.splitIndex = tgt) ∨
              ∃ edge ∈ blk.ending.successors,
                AList.lookup indices edge.target = some tgt ∧ edge.arguments = args)) := by
    intro xs
    induction xs with
    | nil =>
      intro ys h
      cases h
      exact ⟨rfl, fun _ hk => absurd hk (Nat.not_lt_zero _)⟩
    | cons hd tl ih =>
      intro ys h
      rcases hd with ⟨j, blk⟩
      simp only [List.mapM_cons] at h
      cases hTl : tl.mapM (normalizeBlock offset indices splits) with
      | error e =>
        rw [hTl] at h
        cases hHead : normalizeBlock offset indices splits (j, blk) with
        | error _ => rw [hHead] at h; cases h
        | ok _ => simp [hHead, bind, Except.bind] at h
      | ok ytl =>
        rw [hTl] at h
        unfold normalizeBlock at h
        cases hTerm : normalizeTerm indices splits (offset + j) blk.ending with
        | error e =>
          simp only [hTerm, bind, Except.bind] at h
          cases h
        | ok nt =>
          simp only [hTerm, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at h
          cases h
          obtain ⟨hLen, hRest⟩ := ih ytl hTl
          unfold normalizeTerm at hTerm
          refine ⟨by simp [hLen], ?_⟩
          intro k hk
          cases k with
          | zero =>
            refine ⟨⟨some blk.id, blk.params, blk.body, nt⟩, rfl, j, blk, rfl, rfl, rfl, rfl, ?_, ?_, ?_⟩
            · intro t c hJep
              cases hEnd : blk.ending with
              | ret _ => rw [hEnd] at hTerm; cases hTerm; cases hJep
              | trap _ => rw [hEnd] at hTerm; cases hTerm; cases hJep
              | jump edge =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hLk : AList.lookup indices edge.target with
                | none => rw [hLk] at hTerm; cases hTerm
                | some _ => rw [hLk] at hTerm; cases hTerm; cases hJep
              | branch _ yes no =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hY : AList.lookup indices yes.target with
                | none => rw [hY] at hTerm; cases hTerm
                | some _ =>
                  cases hN : AList.lookup indices no.target with
                  | none => rw [hY, hN] at hTerm; cases hTerm
                  | some _ =>
                    rw [hY, hN] at hTerm; dsimp only at hTerm
                    cases hSp : splits.find? (·.predIndex == offset + j) with
                    | none => rw [hSp] at hTerm; cases hTerm; cases hJep
                    | some _ => rw [hSp] at hTerm; cases hTerm; cases hJep
            · intro r hr
              cases hEnd : blk.ending with
              | ret ov =>
                rw [hEnd] at hTerm; cases hTerm
                cases ov with
                | none => cases hr
                | some r' => subst hr; simp [retReads]
              | trap _ => rw [hEnd] at hTerm; cases hTerm; cases hr
              | jump edge =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hLk : AList.lookup indices edge.target with
                | none => rw [hLk] at hTerm; cases hTerm
                | some tgtIdx =>
                  rw [hLk] at hTerm; cases hTerm
                  exact hr
              | branch test yes no =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hY : AList.lookup indices yes.target with
                | none => rw [hY] at hTerm; cases hTerm
                | some yIdx =>
                  cases hN : AList.lookup indices no.target with
                  | none => rw [hY, hN] at hTerm; cases hTerm
                  | some nIdx =>
                    rw [hY, hN] at hTerm; dsimp only at hTerm
                    cases hSp : splits.find? (·.predIndex == offset + j) with
                    | none =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hr with rfl | hya | hna
                      · exact List.mem_cons_self
                      · exact List.mem_cons_of_mem _ (List.mem_append_left _ hya)
                      · exact List.mem_cons_of_mem _ (List.mem_append_right _ hna)
                    | some sp =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hr with rfl | hya | hna
                      · exact List.mem_cons_self
                      · exact List.mem_cons_of_mem _ (List.mem_append_left _ hya)
                      · cases hna
            · intro tgt args hEdgeTerm
              cases hEnd : blk.ending with
              | ret _ =>
                rw [hEnd] at hTerm; cases hTerm
                rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, _⟩
                · cases h1
                · cases h2
              | trap _ =>
                rw [hEnd] at hTerm; cases hTerm
                rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, _⟩
                · cases h1
                · cases h2
              | jump edge =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hLk : AList.lookup indices edge.target with
                | none => rw [hLk] at hTerm; cases hTerm
                | some tgtIdx =>
                  rw [hLk] at hTerm; cases hTerm
                  rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, _⟩
                  · cases h1
                    exact Or.inr ⟨edge, by simp [jumpSuccessors], hLk, rfl⟩
                  · cases h2
              | branch test yes no =>
                rw [hEnd] at hTerm; dsimp only at hTerm
                cases hY : AList.lookup indices yes.target with
                | none => rw [hY] at hTerm; cases hTerm
                | some yIdx =>
                  cases hN : AList.lookup indices no.target with
                  | none => rw [hY, hN] at hTerm; cases hTerm
                  | some nIdx =>
                    rw [hY, hN] at hTerm; dsimp only at hTerm
                    cases hSp : splits.find? (·.predIndex == offset + j) with
                    | none =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, hChoice⟩
                      · cases h1
                      · cases h2
                        rcases hChoice with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
                        · exact Or.inr ⟨yes, by simp [branchSuccessors], hY, rfl⟩
                        · exact Or.inr ⟨no, by simp [branchSuccessors], hN, rfl⟩
                    | some sp =>
                      rw [hSp] at hTerm; cases hTerm
                      rcases hEdgeTerm with h1 | ⟨_, _, _, _, _, h2, hChoice⟩
                      · cases h1
                      · cases h2
                        rcases hChoice with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
                        · exact Or.inr ⟨yes, by simp [branchSuccessors], hY, rfl⟩
                        · exact Or.inl ⟨rfl, sp, List.mem_of_find?_eq_some hSp,
                            eq_of_beq (by simpa using List.find?_some hSp), rfl⟩
          | succ k' =>
            exact hRest k' (Nat.lt_of_succ_lt_succ hk)
  obtain ⟨hRealLen, hRealSpec⟩ := hMapM_elem (indexed blocks) realBlocks hRealBlocks
  -- Every reachable `blk ∈ blocks` corresponds to a `nb ∈ norm.blocks` with identical `params` and `body`.
  have hBlkInNorm : ∀ blk ∈ blocks, ∃ nb ∈ norm.blocks, nb.params = blk.params ∧ nb.body = blk.body := by
    intro blk hBlk
    have hEx : ∃ k, k < blocks.length ∧ blocks[k]? = some blk := by
      obtain ⟨k, hk⟩ := List.mem_iff_getElem?.mp hBlk
      have hlt : k < blocks.length := by
        rcases Nat.lt_or_ge k blocks.length with h | h
        · exact h
        · rw [List.getElem?_eq_none h] at hk; cases hk
      exact ⟨k, hlt, hk⟩
    obtain ⟨k, hkLt, hkGet⟩ := hEx
    have hIdxLen : (indexed blocks).length = blocks.length := by
      have h := congrArg List.length (indexed_map_snd blocks)
      simpa only [List.length_map] using h
    obtain ⟨nb, hNbGet, j, blk', hIdxGet, _, hP, hB, _, _, _⟩ := hRealSpec k (hIdxLen.symm ▸ hkLt)
    rw [Backend.Runtime.getElem?_indexed, hkGet] at hIdxGet
    cases hIdxGet
    have hNbReal : nb ∈ realBlocks := List.mem_of_getElem? hNbGet
    exact ⟨nb, List.mem_append_left _ (List.mem_append_right _ hNbReal), hP, hB⟩
  -- Every register `r` defined at a site dominating a reachable block `blk` is in `regIds norm`!
  have hRegIdOfDom : ∀ {blk : BIRBlock lang} {r : Nat} {rty : language.operands.Ty} {usePt : UsePoint},
      blk ∈ blocks →
      (∃ defSite, AList.lookup defs r = some (rty, defSite) ∧
        defSite.DominatesUse gNodes gEdges graph.entry ⟨blk.id, usePt⟩) →
      ∃ slot, regId norm r = some slot := by
    intro blk r rty usePt hBlkMem ⟨defSite, hDefLook, hDom⟩
    obtain ⟨_, hBlkReach⟩ := orderedReachable_mem_subset hOrd hBlkMem
    have hDefBlkReach : defSite.block ∈ BIR.reachableBlocks graph := by
      unfold DefSite.DominatesUse at hDom
      by_cases hSame : defSite.block = blk.id
      · exact hSame ▸ hBlkReach
      · simp only [hSame, ↓reduceIte] at hDom
        unfold BIR.reachableBlocks at hBlkReach ⊢
        rw [mem_reachGraph_iff] at hBlkReach ⊢
        exact graphPath_hits_dominator hBlkReach hDom
    have hDefIn := alist_lookup_mem_local hDefLook
    unfold defs registerFunctionDefTable at hDefIn
    obtain ⟨nDefBlk, hNDefBlkMem, hInBlk⟩ := List.mem_flatMap.mp hDefIn
    obtain ⟨defBlk, hDefBlkGraph, hDefBlkEq⟩ := List.mem_map.mp hNDefBlkMem
    have hDefBlkId : defBlk.id = nDefBlk.id := congrArg Block.id hDefBlkEq
    have hDefBlkParams : defBlk.params = nDefBlk.params := congrArg Block.params hDefBlkEq
    have hDefBlkBody : defBlk.body = nDefBlk.body := congrArg Block.body hDefBlkEq
    rcases List.mem_append.mp hInBlk with hParam | hBodyDef
    · obtain ⟨p, hpMem, hpEq⟩ := List.mem_map.mp hParam
      have hSiteEq : defSite = ⟨nDefBlk.id, .param⟩ := (Prod.mk.inj (Prod.mk.inj hpEq).2).2.symm
      have hIdEq : p.2.id = r := (Prod.mk.inj hpEq).1
      have hDefReach : defBlk.id ∈ BIR.reachableBlocks graph := by
        rw [hDefBlkId, ← (show defSite.block = nDefBlk.id by rw [hSiteEq])]
        exact hDefBlkReach
      have hDefInBlocks := block_in_orderedReachable hOrd hNodesNodup hDefBlkGraph hDefReach
      obtain ⟨nb, hNbMem, hNbParams, _⟩ := hBlkInNorm defBlk hDefInBlocks
      obtain ⟨j, hj⟩ := mem_indexed_exists hNbMem
      obtain ⟨k, hk⟩ := mem_indexed_exists (show p ∈ nb.params by rw [hNbParams, hDefBlkParams]; exact hpMem)
      have hInRegIds : (r, if j == 0 then k else blockBase norm j + k) ∈ regIds norm := by
        unfold regIds
        refine List.mem_flatMap.mpr ⟨(j, nb), hj, ?_⟩
        apply List.mem_append_left
        exact List.mem_map.mpr ⟨(k, p), hk, by cases p; dsimp only; exact congrArg (·, _) hIdEq⟩
      exact alist_lookup_isSome_of_mem hInRegIds
    · obtain ⟨⟨defOp, defIdx⟩, hDefOpMem, hOpDef⟩ := List.mem_flatMap.mp hBodyDef
      obtain ⟨⟨defId, defTy⟩, hIdInDefs, hDefPairEq⟩ := List.mem_map.mp hOpDef
      have hSiteEq : defSite = ⟨nDefBlk.id, .inst defIdx⟩ := (Prod.mk.inj (Prod.mk.inj hDefPairEq).2).2.symm
      have hIdEq : defId = r := (Prod.mk.inj hDefPairEq).1
      have hDefReach : defBlk.id ∈ BIR.reachableBlocks graph := by
        rw [hDefBlkId, ← (show defSite.block = nDefBlk.id by rw [hSiteEq])]
        exact hDefBlkReach
      have hDefInBlocks := block_in_orderedReachable hOrd hNodesNodup hDefBlkGraph hDefReach
      have hDefOpInBlk : (defOp, defIdx) ∈ defBlk.body.zipIdx := by
        rw [hDefBlkBody]; exact hDefOpMem
      obtain ⟨hDefsCov, _⟩ := supported_lcb_inst_shape hBackend hFnMem hEntryReach hDefBlkGraph
        hDefReach hDefOpInBlk ((hBlkSpec defBlk hDefBlkGraph).2.2.2 (defOp, defIdx) hDefOpInBlk).1 hSup
      obtain ⟨off, hOff⟩ := hDefsCov defId defTy hIdInDefs
      obtain ⟨nb, hNbMem, _, hNbBody⟩ := hBlkInNorm defBlk hDefInBlocks
      obtain ⟨j, hj⟩ := mem_indexed_exists hNbMem
      have hDefOpMemBody : defOp ∈ nb.body := by
        rw [hNbBody, hDefBlkBody]
        exact List.mem_of_getElem? (List.mem_zipIdx_iff_getElem?.mp hDefOpMem)
      obtain ⟨i, hi⟩ := mem_indexed_exists hDefOpMemBody
      have hInRegIds : (r, blockBase norm j + instBase j nb i + off) ∈ regIds norm := by
        unfold regIds
        refine List.mem_flatMap.mpr ⟨(j, nb), hj, ?_⟩
        apply List.mem_append_right
        refine List.mem_flatMap.mpr ⟨(i, defOp), hi, ?_⟩
        exact List.mem_map.mpr ⟨(defId, off), hOff, by simp [hIdEq]⟩
      exact alist_lookup_isSome_of_mem hInRegIds
  -- Helper: every `SSARead` used in a reachable block's terminator or instruction lowers via `emitRead`.
  have hReadTermOk : ∀ {blk : BIRBlock lang} {r : Sigma (SSARead language.operands.Ty lang.literal)},
      blk ∈ blocks → r ∈ termReads blk.ending →
      ∃ opnd, emitRead language norm r.2 = .ok opnd := by
    intro blk r hBlkMem hInReads
    obtain ⟨hBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hBlkMem
    rcases r with ⟨rty, read⟩
    cases read with
    | literal lit =>
      obtain ⟨val, hVal⟩ := decodeLiteralWord_some_of_ok (lang := lang) ((hBlkSpec blk hBlkGraph).2.1 _ hInReads)
      exact ⟨.literal val, by simp [emitRead, hVal]⟩
    | value v =>
      have hInUses : (v.id, rty) ∈ (RegTerminator.ofBIR bir.sites.size blk.ending).regUses := by
        unfold RegTerminator.regUses
        apply List.mem_filterMap.mpr
        refine ⟨⟨rty, .value v⟩, ?_, rfl⟩
        cases hEnd : blk.ending with
        | jump e => rw [hEnd] at hInReads; exact hInReads
        | branch _ y n => rw [hEnd] at hInReads; exact hInReads
        | ret ov => cases ov <;> (rw [hEnd] at hInReads; exact hInReads)
        | trap _ => rw [hEnd] at hInReads; cases hInReads
      obtain ⟨slot, hSlot⟩ := hRegIdOfDom hBlkMem ((hBlkSpec blk hBlkGraph).2.2.1 _ hInUses)
      exact ⟨.local slot, by simp [emitRead, hSlot]⟩
  have hReadInstOk : ∀ {blk : BIRBlock lang} {op : SSAOp lang} {idx : Nat}
      {r : Sigma (SSARead language.operands.Ty lang.literal)},
      blk ∈ blocks → (op, idx) ∈ blk.body.zipIdx → r ∈ opReads op →
      ∃ opnd, emitRead language norm r.2 = .ok opnd := by
    intro blk op idx r hBlkMem hOp hInReads
    obtain ⟨hBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hBlkMem
    have storage := firstUnsupported_collapseStorageReady hSup _ hFnMem _ hBlkGraph _
      (List.mem_of_getElem? (List.mem_zipIdx_iff_getElem?.mp hOp))
    obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms storage
    have hOpSpec := (hBlkSpec blk hBlkGraph).2.2.2 _ hOp
    rcases r with ⟨rty, read⟩
    cases read with
    | literal lit =>
      have facts := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp hOpSpec.1).1).2
      have operands := (Bool.and_eq_true_iff.mp facts).1
      have litOk : ssaReadLiteralOk language (lang := lang) ⟨rty, .literal lit⟩ = true := by
        change (⟨rty, .literal lit⟩ : Sigma (SSARead _ lang.literal)) ∈ inst.reads at hInReads
        cases inst with
        | op dst _ args _ _ =>
          cases dst with
          | place => cases regs _ List.mem_cons_self
          | reg => exact operandFacts_ok args locals operands _ hInReads
        | addWithOverflow t dst flag lhs rhs =>
          rcases List.mem_cons.mp hInReads with same | tail
          · have h := (Bool.and_eq_true_iff.mp operands).1
            change OperandFact.check language locals (⟨rty, .literal lit⟩ : Sigma (SSARead _ lang.literal)).2.formationOperand = true
            rw [same]
            exact h
          · have same := List.mem_singleton.mp tail
            have h := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp operands).2).1
            change OperandFact.check language locals (⟨rty, .literal lit⟩ : Sigma (SSARead _ lang.literal)).2.formationOperand = true
            rw [same]
            exact h
        | assign _ _ => cases storage
        | call callee dst args checks =>
          have hm : (OperandFact.literal rty lit.encoding) ∈
              (args.map (fun a => a.2.formationOperand) ++ dst.toList.flatMap (fun d => d.2.formationOperands)) :=
            List.mem_append_left _ (List.mem_map.mpr ⟨_, hInReads, rfl⟩)
          exact List.all_eq_true.mp operands _ hm
        | destructure _ _ | beginLifetime _ | endLifetime _ => cases hInReads
      obtain ⟨val, hVal⟩ := decodeLiteralWord_some_of_ok (lang := lang) litOk
      exact ⟨.literal val, by simp [emitRead, hVal]⟩
    | value v =>
      have hInUses : (v.id, rty) ∈ SSAOp.regUses (RegOp.located origin inst : SSAOp lang) := by
        change (v.id, rty) ∈ inst.regUses
        unfold SSAInst.regUses
        cases hI : inst with
        | destructure src _ =>
          rw [hI] at hInReads
          cases src with
          | register _ => exact List.mem_cons_of_mem _ (List.mem_filterMap.mpr ⟨⟨rty, .value v⟩, hInReads, rfl⟩)
          | materialized _ => exact List.mem_filterMap.mpr ⟨⟨rty, .value v⟩, hInReads, rfl⟩
        | _ =>
          rw [hI] at hInReads
          exact List.mem_filterMap.mpr ⟨⟨rty, .value v⟩, hInReads, rfl⟩
      obtain ⟨slot, hSlot⟩ := hRegIdOfDom hBlkMem (hOpSpec.2 _ hInUses)
      exact ⟨.local slot, by simp [emitRead, hSlot]⟩
  -- Characterize split edges back to their originating reachable block & edge.
  have hSplitOrigin : ∀ sp ∈ splits,
      ∃ blk ∈ blocks, ∃ edge ∈ blk.ending.successors,
        AList.lookup indices edge.target = some sp.targetIndex ∧ edge.arguments = sp.arguments := by
    have go : ∀ (xs : List (Nat × BIRBlock lang)) (nextIdx : Nat) (revAcc : List (SplitEdge lang)),
        (∀ x ∈ xs, x.2 ∈ blocks) →
        (∀ sp ∈ revAcc, ∃ blk ∈ blocks, ∃ edge ∈ blk.ending.successors,
          AList.lookup indices edge.target = some sp.targetIndex ∧ edge.arguments = sp.arguments) →
        ∀ sp ∈ collectSplitEdges.go offset blocks indices xs nextIdx revAcc,
          ∃ blk ∈ blocks, ∃ edge ∈ blk.ending.successors,
            AList.lookup indices edge.target = some sp.targetIndex ∧ edge.arguments = sp.arguments := by
      intro xs
      induction xs with
      | nil =>
        intro nextIdx revAcc _ hAcc sp hsp
        exact hAcc sp (List.mem_reverse.mp hsp)
      | cons pair rest ih =>
        intro nextIdx revAcc hXs hAcc sp hsp
        rcases pair with ⟨j, blk⟩
        have hBlkMem : blk ∈ blocks := hXs (j, blk) List.mem_cons_self
        have hRestMem : ∀ x ∈ rest, x.2 ∈ blocks := fun x hx => hXs x (List.mem_cons_of_mem _ hx)
        unfold collectSplitEdges.go at hsp
        cases hEnd : blk.ending with
        | jump _ | ret _ | trap _ =>
          rw [hEnd] at hsp
          exact ih nextIdx revAcc hRestMem hAcc sp hsp
        | branch test yes no =>
          rw [hEnd] at hsp
          dsimp only at hsp
          split at hsp
          · rename_i hCond
            have hTgtEq : yes.target = no.target := eq_of_beq (Bool.and_eq_true_iff.mp hCond).1
            cases hLk : AList.lookup indices yes.target with
            | none =>
              rw [hLk] at hsp
              exact ih nextIdx revAcc hRestMem hAcc sp hsp
            | some tgtIdx =>
              rw [hLk] at hsp
              apply ih (nextIdx + 1) _ hRestMem _ sp hsp
              intro sp' hsp'
              cases hsp' with
              | head =>
                refine ⟨blk, hBlkMem, no, by simp [hEnd, branchSuccessors], hTgtEq ▸ hLk, rfl⟩
              | tail _ htl => exact hAcc sp' htl
          · exact ih nextIdx revAcc hRestMem hAcc sp hsp
    exact go (indexed blocks) (offset + blocks.length) [] (fun _ hx => mem_indexed_left hx)
      (fun _ hm => nomatch hm)
  -- Lookup invertibility on `indices`: `AList.lookup indices tid = some idx` means `norm.blocks[idx]?`
  -- is the real block for `tid`.
  have hIndexTargetBlk : ∀ {tid : BlockId} {j : Nat} {nb : NormBlock lang},
      AList.lookup indices tid = some j → norm.blocks[j]? = some nb →
      ∃ tgtBlk ∈ blocks, tgtBlk.id = tid ∧ nb.params = tgtBlk.params := by
    intro tid j nb hLk hGet
    have hInIdx := alist_lookup_mem_local hLk
    unfold indices blockIndexTable at hInIdx
    obtain ⟨⟨k, tgtBlk⟩, hkMem, hkEq⟩ := List.mem_map.mp hInIdx
    have hTgtId : tgtBlk.id = tid := (Prod.mk.inj hkEq).1
    have hJEq : offset + k = j := (Prod.mk.inj hkEq).2
    have hTgtMem : tgtBlk ∈ blocks := mem_indexed_left hkMem
    have hkLt : k < blocks.length := getElem?_indexed_lt hkMem
    have hIdxLen : (indexed blocks).length = blocks.length := by
      have h := congrArg List.length (indexed_map_snd blocks)
      simpa only [List.length_map] using h
    obtain ⟨nb', hNb'Get, j', blk', hIdxGet, _, hNb'Params, _, _, _, _⟩ :=
      hRealSpec k (hIdxLen.symm ▸ hkLt)
    have hkGet : blocks[k]? = some tgtBlk := by
      have hGo : ∀ n (ys : List (BIRBlock lang)), (k, tgtBlk) ∈ Backend.Runtime.indexedFrom n ys →
          n ≤ k ∧ ys[k - n]? = some tgtBlk := by
        intro n ys hm
        induction ys generalizing n with
        | nil => cases hm
        | cons a rest ih =>
          simp only [Backend.Runtime.indexedFrom, List.mem_cons, Prod.mk.injEq] at hm
          rcases hm with ⟨rfl, rfl⟩ | htl
          · exact ⟨Nat.le_refl _, by simp⟩
          · obtain ⟨hle, hgt⟩ := ih (n + 1) htl
            have hPos : k - n = (k - (n + 1)) + 1 := by omega
            refine ⟨by omega, ?_⟩
            rw [hPos, List.getElem?_cons_succ]
            exact hgt
      simpa using (hGo 0 blocks hkMem).2
    rw [Backend.Runtime.getElem?_indexed, hkGet] at hIdxGet
    cases hIdxGet
    have hTrampLen : trampoline.length = offset := by
      unfold trampoline offset
      cases entryHasPreds <;> rfl
    have hNormGet : norm.blocks[j]? = some nb' := by
      show (trampoline ++ realBlocks ++ splitBlocks)[j]? = some nb'
      rw [← hJEq, List.append_assoc]
      rw [List.getElem?_append_right (by rw [hTrampLen]; omega)]
      rw [hTrampLen, Nat.add_sub_cancel_left]
      rw [List.getElem?_append_left (by rw [hRealLen, hIdxLen]; exact hkLt)]
      exact hNb'Get
    rw [hNormGet] at hGet
    cases Option.some.inj hGet
    exact ⟨tgtBlk, hTgtMem, hTgtId, hNb'Params⟩
  -- Every block in `norm.blocks` lowers cleanly via `emitBlock`!
  have hBlocksEmitOk : ∃ sBlocks,
      (indexed norm.blocks).mapM (emitBlock language norm) = .ok sBlocks := by
    apply list_mapM_except_ok
    intro pair hPair
    rcases pair with ⟨j, nb⟩
    have hJlt : j < norm.blocks.length := getElem?_indexed_lt hPair
    have hNbGet : norm.blocks[j]? = some nb := by
      have hGo : ∀ n (ys : List (NormBlock lang)), (j, nb) ∈ Backend.Runtime.indexedFrom n ys →
          n ≤ j ∧ ys[j - n]? = some nb := by
        intro n ys hm
        induction ys generalizing n with
        | nil => cases hm
        | cons a rest ih =>
          simp only [Backend.Runtime.indexedFrom, List.mem_cons, Prod.mk.injEq] at hm
          rcases hm with ⟨rfl, rfl⟩ | htl
          · exact ⟨Nat.le_refl _, by simp⟩
          · obtain ⟨hle, hgt⟩ := ih (n + 1) htl
            have hPos : j - n = (j - (n + 1)) + 1 := by omega
            refine ⟨by omega, ?_⟩
            rw [hPos, List.getElem?_cons_succ]
            exact hgt
      simpa using (hGo 0 norm.blocks hPair).2
    have hTrampLen : trampoline.length = offset := by
      unfold trampoline offset
      cases entryHasPreds <;> rfl
    have hIdxLen : (indexed blocks).length = blocks.length := by
      have h := congrArg List.length (indexed_map_snd blocks)
      simpa only [List.length_map] using h
    -- 1. Phis succeed
    have hPhisOk : ∃ phis,
        (if j == 0 then Except.ok []
         else (indexed nb.params).mapM fun p => emitPhi language norm j p.1) = .ok phis := by
      by_cases hj0 : j = 0
      · subst hj0; exact ⟨[], rfl⟩
      · have hjBne : (j == 0) = false := beq_false_of_ne hj0
        simp only [hjBne, Bool.false_eq_true, ↓reduceIte]
        apply list_mapM_except_ok
        intro pPair hPPair
        rcases pPair with ⟨k, p⟩
        have hkLt : k < nb.params.length := getElem?_indexed_lt hPPair
        unfold emitPhi
        have hArmsOk : ∃ arms,
            (incomingEdges norm j).mapM (fun (edgePair : Nat × PhiEdgeArg lang) => do
              let opnd ← match edgePair.2 with
                | .entryParam count =>
                  if k < count then Except.ok (Source.Operand.local k)
                  else Except.error (StageFailure.invalidInput invalidInputRule)
                | .reads args =>
                  match args[k]? with
                  | some ⟨_, read⟩ => emitRead language norm read
                  | none => Except.error (StageFailure.invalidInput invalidInputRule)
              return (edgePair.1, opnd)) = .ok arms := by
          apply list_mapM_except_ok
          intro edgePair hEdgePair
          rcases edgePair with ⟨predIdx, edgeArg⟩
          unfold incomingEdges at hEdgePair
          obtain ⟨⟨pIdx, pNb⟩, hPNbPair, hInEdgesTo⟩ := List.mem_flatMap.mp hEdgePair
          dsimp only at hInEdgesTo
          have hPNbMem : pNb ∈ norm.blocks := mem_indexed_left hPNbPair
          rcases List.mem_append.mp hPNbMem with hPre | hInSplit
          · rcases List.mem_append.mp hPre with hInTramp | hInReal
            · -- Pred is trampoline (`jumpEntryParams 1 paramCount`), so `j = 1` and `nb = entryBlk`!
              unfold trampoline at hInTramp
              cases hEP : entryHasPreds
              · rw [hEP] at hInTramp; cases hInTramp
              · rw [hEP] at hInTramp
                cases List.mem_singleton.mp hInTramp
                simp only [edgesTo] at hInEdgesTo
                split at hInEdgesTo
                · rename_i hTgt1
                  have hJ1 : j = 1 := (eq_of_beq hTgt1).symm
                  cases List.mem_singleton.mp hInEdgesTo
                  -- `nb` is `norm.blocks[1]` = `realBlocks[0]` = `foundEntry`, whose params length is `paramCount`!
                  have hReal0 : 0 < (indexed blocks).length := by
                    rw [hIdxLen]; simp [blocks]
                  obtain ⟨nb0, hNb0Get, _, blk0, hIdx0, _, hNb0Params, _, _, _, _⟩ := hRealSpec 0 hReal0
                  rw [Backend.Runtime.getElem?_indexed] at hIdx0
                  simp only [blocks, List.getElem?_cons_zero, Option.map_some, Option.some.injEq,
                    Prod.mk.injEq] at hIdx0
                  have hBlk0Eq : blk0 = foundEntry := hIdx0.2.symm
                  have hOff1 : offset = 1 := by simp [offset, hEP]
                  have hNorm1 : norm.blocks[1]? = some nb0 := by
                    show (trampoline ++ realBlocks ++ splitBlocks)[1]? = some nb0
                    rw [List.append_assoc, List.getElem?_append_right (by rw [hTrampLen, hOff1]; exact Nat.le_refl _)]
                    rw [hTrampLen, hOff1, Nat.sub_self]
                    rw [List.getElem?_append_left (by rw [hRealLen]; exact hReal0)]
                    exact hNb0Get
                  rw [hJ1, hNorm1] at hNbGet
                  cases Option.some.inj hNbGet
                  have hParamLen : nb.params.length = paramCount := by
                    rw [hNb0Params, hBlk0Eq]
                  have hkLtCount : k < paramCount := hParamLen ▸ hkLt
                  dsimp only
                  rw [ite_eq_left hkLtCount]
                  exact ⟨_, rfl⟩
                · cases hInEdgesTo
            · -- Pred is a real block in `realBlocks`
              obtain ⟨rk, hrkGet⟩ := List.mem_iff_getElem?.mp hInReal
              have hrkLt : rk < realBlocks.length := by
                rcases Nat.lt_or_ge rk realBlocks.length with h | h
                · exact h
                · rw [List.getElem?_eq_none h] at hrkGet; cases hrkGet
              obtain ⟨nbR, hNbRGet, jR, srcBlk, hIdxR, _, _, _, hNoJep, _, hTermEdgeSpec⟩ :=
                hRealSpec rk (hRealLen ▸ hrkLt)
              rw [hrkGet] at hNbRGet; cases Option.some.inj hNbRGet
              have hSrcMem : srcBlk ∈ blocks := mem_indexed_left (List.mem_of_getElem? hIdxR)
              obtain ⟨hSrcGraph, _⟩ := orderedReachable_mem_subset hOrd hSrcMem
              -- Extract `(j, args)` from `edgesTo j pIdx pNb.term`
              have hCaseArgs : ∃ args, edgeArg = .reads args ∧
                  (pNb.term = .jump j args ∨
                    ∃ test y ya n na, pNb.term = .branch test y ya n na ∧
                      ((j = y ∧ args = ya) ∨ (j = n ∧ args = na))) := by
                cases hPT : pNb.term with
                | ret _ | trap _ => rw [hPT] at hInEdgesTo; cases hInEdgesTo
                | jumpEntryParams t c => exact (hNoJep t c hPT).elim
                | jump t args =>
                  rw [hPT] at hInEdgesTo
                  simp only [edgesTo] at hInEdgesTo
                  split at hInEdgesTo
                  · rename_i heq
                    cases List.mem_singleton.mp hInEdgesTo
                    exact ⟨args, rfl, Or.inl (eq_of_beq heq ▸ rfl)⟩
                  · cases hInEdgesTo
                | branch test y ya n na =>
                  rw [hPT] at hInEdgesTo
                  simp only [edgesTo] at hInEdgesTo
                  rcases List.mem_append.mp hInEdgesTo with hY | hN
                  · split at hY
                    · rename_i heq
                      cases List.mem_singleton.mp hY
                      exact ⟨ya, rfl, Or.inr ⟨test, y, ya, n, na, rfl, Or.inl ⟨(eq_of_beq heq).symm, rfl⟩⟩⟩
                    · cases hY
                  · split at hN
                    · rename_i heq
                      cases List.mem_singleton.mp hN
                      exact ⟨na, rfl, Or.inr ⟨test, y, ya, n, na, rfl, Or.inr ⟨(eq_of_beq heq).symm, rfl⟩⟩⟩
                    · cases hN
              obtain ⟨args, hArgEq, hTermProp⟩ := hCaseArgs
              subst hArgEq
              rcases hTermEdgeSpec j args hTermProp with ⟨_, sp, hSpMem, _, hSpIdx⟩ | ⟨edge, hEdge, hLkTgt, hEdgeArgs⟩
              · -- Split target block has empty params, contradicting `k < nb.params.length`!
                exfalso
                have hSplitGe : offset + blocks.length ≤ sp.splitIndex := by
                  have go : ∀ (xs : List (Nat × BIRBlock lang)) (nxt : Nat) (acc : List (SplitEdge lang)),
                      (offset + blocks.length ≤ nxt) →
                      (∀ s ∈ acc, offset + blocks.length ≤ s.splitIndex) →
                      ∀ s ∈ collectSplitEdges.go offset blocks indices xs nxt acc,
                        offset + blocks.length ≤ s.splitIndex := by
                    intro xs
                    induction xs with
                    | nil => intro _ acc _ hA s hs; exact hA s (List.mem_reverse.mp hs)
                    | cons pr rst ih =>
                      intro nxt acc hN hA s hs
                      unfold collectSplitEdges.go at hs
                      cases hPrEnd : pr.2.ending with
                      | jump _ | ret _ | trap _ =>
                        rw [hPrEnd] at hs
                        exact ih nxt acc hN hA s hs
                      | branch _ y n =>
                        rw [hPrEnd] at hs
                        dsimp only at hs
                        split at hs
                        · cases hL : AList.lookup indices y.target with
                          | none => rw [hL] at hs; exact ih nxt acc hN hA s hs
                          | some ti =>
                            rw [hL] at hs
                            apply ih (nxt + 1) _ (by omega) _ s hs
                            intro s' hs'
                            cases hs' with
                            | head => exact hN
                            | tail _ htl => exact hA s' htl
                        · exact ih nxt acc hN hA s hs
                  exact go (indexed blocks) (offset + blocks.length) [] (Nat.le_refl _) (fun _ hm => nomatch hm) sp hSpMem
                have hNbSplit : nb ∈ splitBlocks := by
                  change (trampoline ++ realBlocks ++ splitBlocks)[j]? = some nb at hNbGet
                  rw [List.getElem?_append_right (by rw [List.length_append, hTrampLen, hRealLen, hIdxLen]; omega)] at hNbGet
                  exact List.mem_of_getElem? hNbGet
                obtain ⟨sp', _, hNbEq⟩ := List.mem_map.mp hNbSplit
                rw [← hNbEq] at hkLt
                cases hkLt
              · obtain ⟨tgtBlk, hTgtMem, hTgtId, hNbParams⟩ := hIndexTargetBlk hLkTgt hNbGet
                obtain ⟨tgtGraphBlk, hTgtGraph, hTgtGId, hArgTypes⟩ := (hBlkSpec srcBlk hSrcGraph).1 edge hEdge
                obtain ⟨hTgtBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hTgtMem
                have hSameTgt := block_eq_of_id_eq hNodesNodup hTgtGraph hTgtBlkGraph (hTgtGId.trans hTgtId.symm)
                subst hSameTgt
                have hLenEq : args.length = nb.params.length := by
                  rw [hNbParams, ← hEdgeArgs]
                  have h := congrArg List.length hArgTypes
                  simpa only [List.length_map] using h
                obtain ⟨⟨rty, read⟩, hGetArg, hArgMem⟩ := getElem?_some_of_lt (hLenEq.symm ▸ hkLt)
                have hInReads : (⟨rty, read⟩ : Sigma (SSARead language.operands.Ty lang.literal)) ∈
                    termReads srcBlk.ending := by
                  cases hSrcEnd : srcBlk.ending with
                  | jump e' =>
                    rw [hSrcEnd] at hEdge
                    cases List.mem_singleton.mp hEdge
                    simpa [jumpReads, hEdgeArgs] using hArgMem
                  | branch _ y n =>
                    rw [hSrcEnd] at hEdge
                    simp only [branchSuccessors, List.mem_cons, List.not_mem_nil, or_false] at hEdge
                    rcases hEdge with hEq | hEq
                    · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_left _ (hEdgeArgs ▸ hArgMem))
                    · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_right _ (hEdgeArgs ▸ hArgMem))
                  | ret _ => rw [hSrcEnd] at hEdge; cases hEdge
                  | trap _ => rw [hSrcEnd] at hEdge; cases hEdge
                obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem hInReads
                dsimp only
                rw [hGetArg]
                dsimp only
                rw [hOpnd]
                exact ⟨_, rfl⟩
          · -- Pred is a synthetic split block in `splitBlocks`
            obtain ⟨sp, hSpMem, hPNbEq⟩ := List.mem_map.mp hInSplit
            rw [← hPNbEq] at hInEdgesTo
            simp only [edgesTo] at hInEdgesTo
            split at hInEdgesTo
            · rename_i hTgtEq
              have hJEq : sp.targetIndex = j := eq_of_beq hTgtEq
              cases List.mem_singleton.mp hInEdgesTo
              obtain ⟨srcBlk, hSrcMem, edge, hEdge, hLkTgt, hEdgeArgs⟩ := hSplitOrigin sp hSpMem
              obtain ⟨hSrcGraph, _⟩ := orderedReachable_mem_subset hOrd hSrcMem
              obtain ⟨tgtBlk, hTgtMem, hTgtId, hNbParams⟩ := hIndexTargetBlk (hJEq ▸ hLkTgt) hNbGet
              obtain ⟨tgtGraphBlk, hTgtGraph, hTgtGId, hArgTypes⟩ := (hBlkSpec srcBlk hSrcGraph).1 edge hEdge
              obtain ⟨hTgtBlkGraph, _⟩ := orderedReachable_mem_subset hOrd hTgtMem
              have hSameTgt := block_eq_of_id_eq hNodesNodup hTgtGraph hTgtBlkGraph (hTgtGId.trans hTgtId.symm)
              subst hSameTgt
              have hLenEq : sp.arguments.length = nb.params.length := by
                rw [hNbParams, ← hEdgeArgs]
                have h := congrArg List.length hArgTypes
                simpa only [List.length_map] using h
              obtain ⟨⟨rty, read⟩, hGetArg, hArgMem⟩ := getElem?_some_of_lt (hLenEq.symm ▸ hkLt)
              have hInReads : (⟨rty, read⟩ : Sigma (SSARead language.operands.Ty lang.literal)) ∈
                  termReads srcBlk.ending := by
                cases hSrcEnd : srcBlk.ending with
                | jump e' =>
                  rw [hSrcEnd] at hEdge
                  cases List.mem_singleton.mp hEdge
                  simpa [jumpReads, hEdgeArgs] using hArgMem
                | branch _ y n =>
                  rw [hSrcEnd] at hEdge
                  simp only [branchSuccessors, List.mem_cons, List.not_mem_nil, or_false] at hEdge
                  rcases hEdge with hEq | hEq
                  · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_left _ (hEdgeArgs ▸ hArgMem))
                  · cases hEq; exact List.mem_cons_of_mem _ (List.mem_append_right _ (hEdgeArgs ▸ hArgMem))
                | ret _ => rw [hSrcEnd] at hEdge; cases hEdge
                | trap _ => rw [hSrcEnd] at hEdge; cases hEdge
              obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem hInReads
              dsimp only
              rw [hGetArg]
              dsimp only
              rw [hOpnd]
              exact ⟨_, rfl⟩
            · cases hInEdgesTo
        obtain ⟨arms, hArms⟩ := hArmsOk
        dsimp only
        rw [hArms]
        exact ⟨_, rfl⟩
    -- 2. Body instructions and terminator succeed (by case on trampoline / real / split block)
    have hBodyTermOk :
        (∃ insts, (indexed nb.body).mapM (fun (pair : Nat × SSAOp lang) =>
          emitInst language norm (blockBase norm j + instBase j nb pair.1) pair.2) = .ok insts) ∧
        (∃ term, emitTerm language norm nb.term = .ok term) := by
      have hNbMem : nb ∈ norm.blocks := mem_indexed_left hPair
      rcases List.mem_append.mp hNbMem with hPre | hInSplit
      · rcases List.mem_append.mp hPre with hInTramp | hInReal
        · unfold trampoline at hInTramp
          cases hEP : entryHasPreds
          · rw [hEP] at hInTramp; cases hInTramp
          · rw [hEP] at hInTramp
            cases List.mem_singleton.mp hInTramp
            exact ⟨⟨[], rfl⟩, ⟨.jump 1, rfl⟩⟩
        · obtain ⟨rk, hrkGet⟩ := List.mem_iff_getElem?.mp hInReal
          have hrkLt : rk < realBlocks.length := by
            rcases Nat.lt_or_ge rk realBlocks.length with h | h
            · exact h
            · rw [List.getElem?_eq_none h] at hrkGet; cases hrkGet
          obtain ⟨nbR, hNbRGet, _, srcBlk, hIdxR, _, _, hNbBody, _, hReadsProp, _⟩ :=
            hRealSpec rk (hRealLen ▸ hrkLt)
          rw [hrkGet] at hNbRGet; cases Option.some.inj hNbRGet
          have hSrcMem : srcBlk ∈ blocks := mem_indexed_left (List.mem_of_getElem? hIdxR)
          obtain ⟨hSrcGraph, hSrcReach⟩ := orderedReachable_mem_subset hOrd hSrcMem
          refine ⟨?_, ?_⟩
          · apply list_mapM_except_ok
            intro opPair hOpPair
            rcases opPair with ⟨i, op⟩
            have hOpMem : op ∈ srcBlk.body := hNbBody ▸ mem_indexed_left hOpPair
            obtain ⟨idx, hIdx⟩ := mem_zipIdx_of_mem hOpMem
            obtain ⟨_, hEmitInst⟩ := supported_lcb_inst_shape hBackend hFnMem hEntryReach hSrcGraph
              hSrcReach hIdx ((hBlkSpec srcBlk hSrcGraph).2.2.2 (op, idx) hIdx).1 hSup
            exact hEmitInst norm (blockBase norm j + instBase j nb i)
              (fun r hr => hReadInstOk hSrcMem hIdx hr)
          · cases hTerm : nb.term with
            | ret ov =>
              cases ov with
              | none => exact ⟨_, rfl⟩
              | some r =>
                obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem (hReadsProp r (by simp [hTerm]))
                unfold emitTerm
                simp only [hOpnd, bind, Except.bind, pure, Except.pure]
                exact ⟨_, rfl⟩
            | trap _ => exact ⟨_, rfl⟩
            | jump _ _ => exact ⟨_, rfl⟩
            | jumpEntryParams _ _ => exact ⟨_, rfl⟩
            | branch test y _ n _ =>
              obtain ⟨opnd, hOpnd⟩ := hReadTermOk hSrcMem (hReadsProp ⟨lang.bool, test⟩ (by simp [hTerm]))
              unfold emitTerm
              simp only [hOpnd, bind, Except.bind, pure, Except.pure]
              exact ⟨_, rfl⟩
      · obtain ⟨sp, _, hNbEq⟩ := List.mem_map.mp hInSplit
        rw [← hNbEq]
        exact ⟨⟨[], rfl⟩, ⟨.jump sp.targetIndex, rfl⟩⟩
    obtain ⟨phis, hPhis⟩ := hPhisOk
    obtain ⟨⟨insts, hInsts⟩, ⟨term, hTerm⟩⟩ := hBodyTermOk
    unfold emitBlock
    dsimp only
    cases hJ0 : (j == 0)
    · rw [hJ0] at hPhis
      simp only [Bool.false_eq_true, ↓reduceIte] at hPhis ⊢
      rw [hPhis, hInsts, hTerm]
      exact ⟨_, rfl⟩
    · simp only [↓reduceIte]
      rw [hInsts, hTerm]
      exact ⟨_, rfl⟩
  obtain ⟨sBlocks, hSBlocks⟩ := hBlocksEmitOk
  have hAdaptOk : ∃ body, adaptGraph language graph = .ok body := by
    unfold adaptGraph
    simp only [hNormOk, bind, Except.bind]
    rw [hSBlocks]
    exact ⟨_, rfl⟩
  obtain ⟨body, hBody⟩ := hAdaptOk
  have hEmitOk : emitBIRUnvalidated (language := language) bir = .ok
      { body := body, additionalJobs := additionalJobsFor bir.entry bir.functions,
        sites := bir.sites, runtimeInput := runtimeBytes diagnostics } := by
    unfold emitBIRUnvalidated
    simp [hBackend, hCap, hLink, hSup, hDiag, hFnLook, hBody, bind, Except.bind, pure, Except.pure]
  exact ⟨_, hEmitOk⟩

/-- Universal refusal classification for `EmitLCB.emit` on any well-formed LCB `BIR`,
matching the first three branches of `Concrete.Interfaces.PassFunctions.emitEntry.refusal`
and the fourth branch up to the `LCBEncoding` conjunct (which P6b owns). -/
theorem emitBIR_error_of_wf {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {failure : StageFailure}
    (hBackend : profile.backend = .lcb)
    (hWF : BIR.WF (language := language) bir)
    (hErr : emitBIR (language := language) bir = .error failure) :
    (LCBInput.trapCapacity < bir.sites.size ∧
      failure = .resource (LCBInput.trapCapacityRefusal bir.sites.size)) ∨
    (¬ (LCBInput.trapCapacity < bir.sites.size) ∧
      bir.requiresLCBLinking = true ∧
      failure = .lcbLinkingUnavailable) ∨
    (¬ (LCBInput.trapCapacity < bir.sites.size) ∧
      bir.requiresLCBLinking = false ∧
      ∃ cause, firstUnsupported (language := language) bir = some cause ∧
        failure = .unsupportedFeature profile cause) ∨
    (¬ (LCBInput.trapCapacity < bir.sites.size) ∧
      bir.requiresLCBLinking = false ∧
      firstUnsupported (language := language) bir = none ∧
      ∃ reason output, emitBIRUnvalidated (language := language) bir = .ok output ∧
        validateJobs output = .error reason ∧
        failure = .invalidLCBJob reason) := by
  by_cases hCap : LCBInput.trapCapacity < bir.sites.size
  · have hRef := emitBIR_refusal_capacity (language := language) hBackend hCap
    rw [hRef] at hErr; cases Except.error.inj hErr
    exact Or.inl ⟨hCap, rfl⟩
  · cases hLink : bir.requiresLCBLinking with
    | true =>
      have hRef := emitBIR_refusal_linking (language := language) hBackend hCap hLink
      rw [hRef] at hErr; cases Except.error.inj hErr
      exact Or.inr (Or.inl ⟨hCap, rfl, rfl⟩)
    | false =>
      cases hSup : firstUnsupported (language := language) bir with
      | some cause =>
        have hRef := emitBIR_refusal_firstUnsupported (language := language) hBackend hCap hLink hSup
        rw [hRef] at hErr; cases Except.error.inj hErr
        exact Or.inr (Or.inr (Or.inl ⟨hCap, rfl, cause, rfl, rfl⟩))
      | none =>
        obtain ⟨output, hUnval⟩ := emitBIRUnvalidated_ok_of_wf hBackend hWF hCap hLink hSup
        cases hVal : validateJobs output with
        | error reason =>
          have hRef := emitBIR_refusal_invalidJob hUnval hVal
          rw [hRef] at hErr; cases Except.error.inj hErr
          exact Or.inr (Or.inr (Or.inr ⟨hCap, rfl, rfl, reason, output, hUnval, hVal, rfl⟩))
        | ok u =>
          cases u
          unfold emitBIR at hErr
          simp [hUnval, hVal, Except.mapError, bind, Except.bind, pure, Except.pure] at hErr

end Final

/-! ## Focused kernel-checked controls -/

section Controls

private abbrev cLang : CoreLanguage := sliceLanguage slice0
private abbrev cLow : LoweringLanguage cLang.operands.Ty := sliceLoweringLanguage slice0
private abbrev cU8 : cLang.operands.Ty := cLow.intTy .u8
private abbrev cI8 : cLang.operands.Ty := cLow.intTy .i8
private abbrev cU32 : cLang.operands.Ty := cLow.intTy .u32

private def ctrlMain : FnId := ⟨⟨⟨⟨"p6a"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩
private def ctrlHelper : FnId := ⟨⟨⟨⟨"p6a"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"helper"⟩], by decide⟩, ⟨"helper"⟩⟩

private def ctrlPath : SourcePath :=
  match SourcePath.parse (SourceText.ofBytes "src/main.con".toUTF8.data.toList) with
  | .ok p => p
  | .error _ => mainSourcePath

private def ctrlProject : Project :=
  Project.singleton ctrlPath (SourceText.ofBytes r#"fn main() -> u8 { return 255 + 1; }"#.toUTF8.data.toList)

private def ctrlOrigin0 : Origin :=
  ⟨⟨0⟩, ⟨⟨0⟩, 29, 30, 1, 30⟩, ⟨.function ctrlMain, ⟨[]⟩⟩⟩

private def ctrlOrigin1 : Origin :=
  ⟨⟨1⟩, ⟨⟨0⟩, 25, 28, 1, 26⟩, ⟨.function ctrlMain, ⟨[]⟩⟩⟩

private def ctrlProfile : Profile := ⟨.lcb, .x86_64Linux, 8, 4096, 1000000⟩

private def addOvfBIR (p : Profile) (t : IntTy) (lhsBytes rhsBytes : List UInt8) : BIR cLow p :=
  let ty := cLow.intTy t
  let b0 : Final.BIRBlock cLow :=
    { id := ⟨0⟩
      params := []
      body := [.located ctrlOrigin0 (.addWithOverflow t (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨lhsBytes⟩) (.literal ⟨rhsBytes⟩))]
      ending := .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [⟨ty, .value ⟨0⟩⟩]⟩
      boundaryOrigins := [] }
  let b1 : Final.BIRBlock cLow :=
    { id := ⟨1⟩, params := [], body := [], ending := .trap ⟨0⟩, boundaryOrigins := [] }
  let b2 : Final.BIRBlock cLow :=
    { id := ⟨2⟩, params := [⟨ty, ⟨2⟩⟩], body := [], ending := .ret (some ⟨ty, .value ⟨2⟩⟩), boundaryOrigins := [] }
  { project := ctrlProject
    entry := ctrlMain
    signatures := [(ctrlMain, ⟨[], some ty⟩)]
    functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1, b2]⟩)]
    layouts := []
    sites := #[⟨.overflow, ctrlOrigin0⟩]
    mutableLocals := []
    declarations := [] }

private theorem emit_ok_of_unval_val {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {bir : BIR lang profile} {out : LCBInput profile}
    (hU : emitBIRUnvalidated (language := language) bir = .ok out)
    (hV : validateJobs out = .ok ()) :
    emitBIR (language := language) bir = .ok out := by
  unfold emitBIR
  rw [hU]
  simp [hV, Except.mapError, bind, Except.bind, pure, Except.pure]

private def unwrapLCB {p : Profile} (e : Except StageFailure (LCBInput p)) : LCBInput p :=
  match e with
  | .ok o => o
  | .error _ => ⟨unreachableHelperBody, [], #[], ByteArray.empty⟩

private def ctrlBirU8 : BIR cLow ctrlProfile := addOvfBIR ctrlProfile .u8 [20] [22]
private def ctrlOutU8 : LCBInput ctrlProfile := unwrapLCB (emitBIRUnvalidated (language := cLang) ctrlBirU8)

private def ctrlBirI8 : BIR cLow ctrlProfile := addOvfBIR ctrlProfile .i8 [127] [1]
private def ctrlOutI8 : LCBInput ctrlProfile := unwrapLCB (emitBIRUnvalidated (language := cLang) ctrlBirI8)

private def ctrlBirLoop : BIR cLow ctrlProfile :=
  let b0 : Final.BIRBlock cLow :=
    { id := ⟨0⟩, params := [], body := [], ending := .jump ⟨⟨0⟩, []⟩, boundaryOrigins := [] }
  { project := ctrlProject, entry := ctrlMain, signatures := [(ctrlMain, ⟨[], some cU8⟩)],
    functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], layouts := [], sites := #[],
    mutableLocals := [], declarations := [] }
private def ctrlOutLoop : LCBInput ctrlProfile := unwrapLCB (emitBIRUnvalidated (language := cLang) ctrlBirLoop)

private def ctrlBirSplit : BIR cLow ctrlProfile :=
  let b0 : Final.BIRBlock cLow :=
    { id := ⟨0⟩, params := [],
      body := [.located ctrlOrigin0 (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[20]⟩) (.literal ⟨[22]⟩))],
      ending := .branch (.value ⟨1⟩) ⟨⟨1⟩, [⟨cU8, .literal ⟨[7]⟩⟩]⟩ ⟨⟨1⟩, [⟨cU8, .value ⟨0⟩⟩]⟩,
      boundaryOrigins := [] }
  let b1 : Final.BIRBlock cLow :=
    { id := ⟨1⟩, params := [⟨cU8, ⟨2⟩⟩], body := [], ending := .ret (some ⟨cU8, .value ⟨2⟩⟩),
      boundaryOrigins := [] }
  { project := ctrlProject, entry := ctrlMain, signatures := [(ctrlMain, ⟨[], some cU8⟩)],
    functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0, b1]⟩)], layouts := [], sites := #[],
    mutableLocals := [], declarations := [] }
private def ctrlOutSplit : LCBInput ctrlProfile := unwrapLCB (emitBIRUnvalidated (language := cLang) ctrlBirSplit)

private def ctrlBirDeadHelper : BIR cLow ctrlProfile :=
  let b0 : Final.BIRBlock cLow :=
    { id := ⟨0⟩, params := [], body := [], ending := .ret (some ⟨cU8, .literal ⟨[42]⟩⟩),
      boundaryOrigins := [] }
  let bDead : Final.BIRBlock cLow :=
    { id := ⟨1⟩, params := [],
      body := [.located ctrlOrigin0 (.call ctrlHelper (some ⟨cU8, .reg ⟨0⟩⟩) [] [])],
      ending := .ret (some ⟨cU8, .value ⟨0⟩⟩), boundaryOrigins := [] }
  let h0 : Final.BIRBlock cLow :=
    { id := ⟨0⟩, params := [],
      body := [.located ctrlOrigin1 (.call ctrlMain (some ⟨cU8, .reg ⟨0⟩⟩) [] [])],
      ending := .ret (some ⟨cU8, .value ⟨0⟩⟩), boundaryOrigins := [] }
  { project := ctrlProject, entry := ctrlMain,
    signatures := [(ctrlMain, ⟨[], some cU8⟩), (ctrlHelper, ⟨[], some cU8⟩)],
    functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0, bDead]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)],
    layouts := [], sites := #[], mutableLocals := [], declarations := [] }
private def ctrlOutDeadHelper : LCBInput ctrlProfile :=
  unwrapLCB (emitBIRUnvalidated (language := cLang) ctrlBirDeadHelper)

private def ctrlBirTooManyParams : BIR cLow ctrlProfile :=
  let params : List (Sigma (SSAValue cLang.operands.Ty)) :=
    (List.range 9).map fun i => ⟨cU8, ⟨i⟩⟩
  let b0 : Final.BIRBlock cLow :=
    { id := ⟨0⟩, params := params, body := [], ending := .ret (some ⟨cU8, .literal ⟨[42]⟩⟩),
      boundaryOrigins := [] }
  { project := ctrlProject, entry := ctrlMain,
    signatures := [(ctrlMain, ⟨List.replicate 9 cU8, some cU8⟩)],
    functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], layouts := [], sites := #[],
    mutableLocals := [], declarations := [] }
private def ctrlOutTooManyParams : LCBInput ctrlProfile :=
  unwrapLCB (emitBIRUnvalidated (language := cLang) ctrlBirTooManyParams)

-- Positive control: `u8` `addWithOverflow` passes `emit` (including `validateJob = .ok ()`),
-- satisfies `RuntimeMatches`, and produces exact `qbeDiagnostics`.
example :
    emitBIR (language := cLang) ctrlBirU8 = .ok ctrlOutU8 ∧
    validateJob (LCBJob.lcbFunctionJob ctrlOutU8.body) = .ok () ∧
    ctrlOutU8.runtimeInput =
      (Backend.Runtime.qbeDiagnostics ["concrete: trap: overflow at src/main.con:1:30 (site 0)\n"]).toUTF8 := by
  have hU : emitBIRUnvalidated (language := cLang) ctrlBirU8 = .ok ctrlOutU8 := rfl
  have hV : validateJobs ctrlOutU8 = .ok () := by decide +kernel
  exact ⟨emit_ok_of_unval_val hU hV, by decide +kernel, rfl⟩

-- Positive control: signed `i8` `addWithOverflow` is in LCB's 16-bit word profile and passes `emit`.
example :
    emitBIR (language := cLang) ctrlBirI8 = .ok ctrlOutI8 ∧
    validateJob (LCBJob.lcbFunctionJob ctrlOutI8.body) = .ok () := by
  have hU : emitBIRUnvalidated (language := cLang) ctrlBirI8 = .ok ctrlOutI8 := rfl
  have hV : validateJobs ctrlOutI8 = .ok () := by decide +kernel
  exact ⟨emit_ok_of_unval_val hU hV, by decide +kernel⟩

-- Positive control: zero-slot self-loop on entry inserts block-0 trampoline and passes `validateJob`.
example :
    emitBIR (language := cLang) ctrlBirLoop = .ok ctrlOutLoop ∧
    ctrlOutLoop.body.blocks.size = 2 ∧
    validateJob (LCBJob.lcbFunctionJob ctrlOutLoop.body) = .ok () := by
  have hU : emitBIRUnvalidated (language := cLang) ctrlBirLoop = .ok ctrlOutLoop := rfl
  have hV : validateJobs ctrlOutLoop = .ok () := by decide +kernel
  exact ⟨emit_ok_of_unval_val hU hV, rfl, by decide +kernel⟩

-- Positive control: same-target parameterized branch splits the `no` edge so `phi.incoming`
-- has two distinct canonical predecessor labels and passes `validateJob`.
example :
    emitBIR (language := cLang) ctrlBirSplit = .ok ctrlOutSplit ∧
    ctrlOutSplit.body.blocks.size = 3 ∧
    validateJob (LCBJob.lcbFunctionJob ctrlOutSplit.body) = .ok () := by
  have hU : emitBIRUnvalidated (language := cLang) ctrlBirSplit = .ok ctrlOutSplit := rfl
  have hV : validateJobs ctrlOutSplit = .ok () := by decide +kernel
  exact ⟨emit_ok_of_unval_val hU hV, rfl, by decide +kernel⟩

-- Positive control: unreachable helper function (with a call inside it!) and unreachable block
-- in entry are handled cleanly: `additionalJobs` gets a validated, uniquely named job.
example :
    emitBIR (language := cLang) ctrlBirDeadHelper = .ok ctrlOutDeadHelper ∧
    List.map Prod.fst ctrlOutDeadHelper.additionalJobs = [ctrlHelper] ∧
    List.map (fun p => p.2.code.symbol.name) ctrlOutDeadHelper.additionalJobs = ["concrete_fn_0"] ∧
    validateJob (LCBJob.lcbFunctionJob ctrlOutDeadHelper.body) = .ok () ∧
    (∀ pair ∈ ctrlOutDeadHelper.additionalJobs, validateJob pair.2 = .ok ()) := by
  have hU : emitBIRUnvalidated (language := cLang) ctrlBirDeadHelper = .ok ctrlOutDeadHelper := rfl
  have hV : validateJobs ctrlOutDeadHelper = .ok () := by decide +kernel
  refine ⟨emit_ok_of_unval_val hU hV, rfl, rfl, by decide +kernel, ?_⟩
  intro pair hPair
  cases List.mem_singleton.mp hPair
  exact helperJob_validateJob 0

-- Negative control: `u32` width exceeds LCB's 16-bit profile and is refused with exact `firstUnsupported`.
example :
    emitBIR (language := cLang) (addOvfBIR ctrlProfile .u32 [1, 0, 0, 0] [2, 0, 0, 0]) =
      .error (.unsupportedFeature ctrlProfile (.unsupportedWidth .u32 ctrlMain .signatureResult)) := by
  rfl

-- Negative control: `.load` storage form is refused with exact `firstUnsupported`.
example :
    let b0 : Final.BIRBlock cLow :=
      { id := ⟨0⟩, params := [],
        body := [.synthetic (.instOperand ctrlMain ⟨0⟩ 0 0) (.load .copy (ty := cU8) ⟨0⟩ ⟨⟨0⟩, []⟩)],
        ending := .ret (some ⟨cU8, .value ⟨0⟩⟩), boundaryOrigins := [] }
    let bir : BIR cLow ctrlProfile :=
      { project := ctrlProject, entry := ctrlMain, signatures := [(ctrlMain, ⟨[], some cU8⟩)],
        functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩)], layouts := [], sites := #[],
        mutableLocals := [], declarations := [] }
    emitBIR (language := cLang) bir =
      .error (.unsupportedFeature ctrlProfile (.unsupportedStorage .load ctrlMain (.instruction ⟨0⟩ 0))) := by
  rfl

-- Negative control: linking refusal (`requiresLCBLinking`) takes precedence over `firstUnsupported`
-- (even when the entry also uses unsupported width `u32`).
example :
    let b0 : Final.BIRBlock cLow :=
      { id := ⟨0⟩, params := [],
        body := [.located ctrlOrigin0 (.call ctrlHelper (some ⟨cU32, .reg ⟨0⟩⟩) [] [])],
        ending := .ret (some ⟨cU32, .value ⟨0⟩⟩), boundaryOrigins := [] }
    let h0 : Final.BIRBlock cLow :=
      { id := ⟨0⟩, params := [], body := [], ending := .ret (some ⟨cU32, .literal ⟨[1, 0, 0, 0]⟩⟩),
        boundaryOrigins := [] }
    let bir : BIR cLow ctrlProfile :=
      { project := ctrlProject, entry := ctrlMain,
        signatures := [(ctrlMain, ⟨[], some cU32⟩), (ctrlHelper, ⟨[], some cU32⟩)],
        functions := [(ctrlMain, [], ⟨⟨0⟩, #[b0]⟩), (ctrlHelper, [], ⟨⟨0⟩, #[h0]⟩)],
        layouts := [], sites := #[], mutableLocals := [], declarations := [] }
    emitBIR (language := cLang) bir = .error .lcbLinkingUnavailable := by
  rfl

-- Negative control: >8 entry parameters succeeds in `emitBIRUnvalidated` and is refused by `emit`
-- with `.invalidLCBJob (.admission (.resourceLimit "parameters" 9 8))`.
example :
    emitBIRUnvalidated (language := cLang) ctrlBirTooManyParams = .ok ctrlOutTooManyParams ∧
    emitBIR (language := cLang) ctrlBirTooManyParams =
      .error (.invalidLCBJob (.admission (.resourceLimit "parameters" 9 8))) := by
  have hU : emitBIRUnvalidated (language := cLang) ctrlBirTooManyParams = .ok ctrlOutTooManyParams := rfl
  have hV : validateJobs ctrlOutTooManyParams =
      .error (.admission (.resourceLimit "parameters" 9 8)) := by
    decide +kernel
  exact ⟨hU, emitBIR_refusal_invalidJob hU hV⟩

-- Negative control: calling `EmitLCB.emitBIR` on an LLVM profile fails closed.
example :
    let llvmProf : Profile := ⟨.llvm, .x86_64Linux, 8, 4096, 1000000⟩
    emitBIR (language := cLang) (addOvfBIR llvmProf .u8 [20] [22]) = .error (.unsupportedProfile wrongBackendRule) := by
  rfl

end Controls

end Concrete.Backend.EmitLCB

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Backend.EmitLCB.assembleFunction.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.EmitLCB.collectSplitEdges.go.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.EmitLCB.instDefs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.EmitLCB.instWidth.eq_1
