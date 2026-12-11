import ConcreteChecks.StageInterfaces.Fixtures

open Concrete
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface StageGrammar

namespace StageInterfaceControls

def storeRoot : PlaceId := ⟨0⟩
def storePlace : MemoryPlace Unit () := ⟨⟨storeRoot, []⟩, .materialized⟩
def storeValue : testLanguage.operands.Val := .scalar (.int .u8 42)

def storingMemory (project : Project) : Memory testLowering testProfile :=
  let block : MemoryBlock testLowering := ⟨⟨0⟩, [],
    [⟨testOrigin, .beginLifetime storeRoot⟩, ⟨testOrigin, .bind storePlace (.literal ⟨[42]⟩)⟩],
    .ret none, []⟩
  ⟨project, Exec.Demo.mainF, [], [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[block]⟩)],
    [(Exec.Demo.mainF, [(storeRoot, .scalar 1 1)])], [(Exec.Demo.mainF, [(storeRoot, .materialized)])],
    [(Exec.Demo.mainF, [storeRoot])], []⟩

def storeInitial : MemoryRegisters testLanguage testProfile :=
  ⟨⟨Exec.Demo.mainF, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

def storeBlock : Mem.Block :=
  ⟨⟨0⟩, 1, 1, 1, true, false, [.uninit]⟩

def storeRange : Hybrid.Range :=
  ⟨⟨⟨0⟩, 1, some ⟨0⟩⟩, 1, 1⟩

def storeBefore : MemoryRegisters testLanguage testProfile :=
  {storeInitial with
    instruction := 1
    live := [storeRoot]
    materialized := [(storeRoot, storeRange)]
    bytes := ⟨[(⟨0⟩, storeBlock)], 1⟩}

def storeAfter : MemoryRegisters testLanguage testProfile :=
  {storeBefore with
    instruction := 2
    initialized := [storeRoot]
    bytes := ⟨[(⟨0⟩, {storeBlock with bytes := [.init 42 none]})], 1⟩}

example (project : Project) : (storingMemory project).Step (language := testLanguage) storeInitial storeBefore := by
  refine ⟨_, rfl, {storeBefore with instruction := 0}, ⟨by decide, Or.inr ?_⟩, rfl⟩
  exact ⟨rfl, ⟨⟨1, 1, .nil⟩, rfl, Or.inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, storeBefore.bytes, rfl, rfl⟩⟩⟩

def returningMIR (project : Project) : MIR testLowering testProfile :=
  ⟨project, Exec.Demo.mainF, [(Exec.Demo.mainF, ⟨[], some ()⟩)],
    [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[42]⟩⟩), []⟩]⟩)], [], []⟩

def returningMemory (project : Project) : Memory testLowering testProfile :=
  ⟨project, Exec.Demo.mainF, (returningMIR project).signatures,
    [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[0]⟩⟩), []⟩]⟩)],
    [], [], [], []⟩

abbrev zeroLanguage : CoreLanguage :=
  {testLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    operands := {testLanguage.operands with isCopy := fun _ => false}
    safety := fun _ => []
    layout := fun _ _ _ => some ⟨0, 1, .nil⟩
    scalarType := fun _ => none
    literal := fun _ _ => none
    literalCopy := by intros; contradiction
    operation := fun _ opcode inputs _ values _ addresses before result effects after =>
      opcode = .named ⟨"constructEmpty"⟩ ∧ inputs = [] ∧ values = [] ∧ addresses = [] ∧
      result = .scalar .unit ∧ effects = [] ∧ after = before
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h wf
      obtain ⟨_, _, _, _, _, _, rfl⟩ := h
      exact ⟨wf, Nat.le_refl _, fun _ block found live => ⟨block, found, live, rfl, rfl, rfl, rfl⟩⟩
    preservesOwnIdsBounded := by
      intro _ _ _ _ _ _ _ before _ _ after h wf
      obtain ⟨_, _, _, _, _, _, rfl⟩ := h
      exact wf}

def zeroMemory (project : Project) : Memory testLowering testProfile :=
  let block : MemoryBlock testLowering := ⟨⟨0⟩, [],
    [⟨testOrigin, .beginLifetime storeRoot⟩, ⟨testOrigin, .op (opcode := .named ⟨"constructEmpty"⟩) storePlace () .nil⟩,
      ⟨testOrigin, .endLifetime storeRoot⟩], .ret none, []⟩
  {(storingMemory project) with
    functions := [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩, #[block]⟩)]
    layouts := [(Exec.Demo.mainF, [(storeRoot, ⟨0, 1, .nil⟩)])]}

def zeroStarted : MemoryRegisters zeroLanguage testProfile :=
  {storeInitial with instruction := 1, live := [storeRoot]}

def zeroBound : MemoryRegisters zeroLanguage testProfile :=
  {zeroStarted with
    instruction := 2
    initialized := [storeRoot]
    zeroValues := [(storeRoot, .scalar .unit)]}

def splitField : FieldId := ⟨.struct ⟨Exec.Demo.mainF.module, ⟨"record"⟩⟩, ⟨"item"⟩⟩

abbrev splitLanguage : CoreLanguage :=
  {zeroLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    fieldType := fun _ _ => some ()
    activeFields := fun _ _ _ => some [splitField]}

def shadowRoot : PlaceId := ⟨1⟩

def shadowMIR (project : Project) : MIR testLowering testProfile :=
  let block : MIRGraph testLowering := ⟨⟨0⟩, #[⟨⟨0⟩, [],
    [⟨testOrigin, .op (opcode := .named ⟨"constructEmpty"⟩) (ty := ()) ⟨storeRoot, []⟩ () .nil []⟩], .ret none, []⟩]⟩
  ⟨project, Exec.Demo.mainF, [], [(Exec.Demo.mainF, [(storeRoot, ())], block)], [], []⟩

def shadowMemory (project : Project) : Memory testLowering testProfile :=
  let place : MemoryPlace Unit () := ⟨⟨shadowRoot, []⟩, .virtual⟩
  let block : MemoryGraph testLowering := ⟨⟨0⟩, #[⟨⟨0⟩, [],
    [⟨testOrigin, .beginLifetime shadowRoot⟩, ⟨testOrigin, .op (opcode := .named ⟨"constructEmpty"⟩) place () .nil⟩],
    .ret none, []⟩]⟩
  {(zeroMemory project) with
    functions := [(Exec.Demo.mainF, [(storeRoot, ()), (shadowRoot, ())], block)]
    storage := [(Exec.Demo.mainF, [(storeRoot, .materialized), (shadowRoot, .virtual)])]}

def projectedStorePlace : MemoryPlace Unit () :=
  ⟨⟨storeRoot, [splitField]⟩, .materialized⟩

abbrev projectedLanguage : CoreLanguage :=
  {testLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    fieldType := fun _ _ => some ()
    layout := fun _ _ _ => some ⟨1, 1, .cons splitField 0 (.scalar 1 1) .nil⟩}

abbrev linearProjectedLanguage : CoreLanguage :=
  {projectedLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    operands := {projectedLanguage.operands with isCopy := fun _ => false}
    literal := fun _ _ => none
    literalCopy := by intros; contradiction
    safety := fun _ => []}

abbrev projectedZeroLanguage : CoreLanguage :=
  {splitLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    operands := {splitLanguage.operands with isCopy := fun _ => true}
    literalCopy := by intros; rfl
    safety := fun _ => []
    field := fun _ _ => some (.scalar .unit)
    replaceField := fun _ _ value => some value}

def alternateRange : Hybrid.Range :=
  {storeRange with ptr := {storeRange.ptr with addr := 2}}

def alternateBacking : MemoryRegisters testLanguage testProfile :=
  {storeAfter with
    materialized := [(storeRoot, alternateRange)]
    bytes := ⟨[(⟨0⟩, {storeBlock with base := 2, bytes := [.init 42 none]})], 1⟩}

def resolvedStore (range : Hybrid.Range) : OperationAddress Unit :=
  ⟨(), storeRoot, [], some range, ⟨0⟩, .bytes⟩

abbrev erasureLanguage : CoreLanguage :=
  {zeroLanguage with
    zeroSizedConstructor := fun _ _ _ _ => false
    zeroSizedConstructorSound := fun _ _ _ _ h => absurd h Bool.false_ne_true
    operands := testLanguage.operands
    safety := fun _ => []
    layout := fun _ _ _ => some ⟨1, 1, .nil⟩
    literal := fun _ encoding =>
      if encoding.isEmpty then some (.other ()) else some (.scalar (.int .u8 0))
    literalCopy := by intros; rfl
    encodeOther := fun _ _ _ => some [(0, [.init 42 none])]
    decodeOther := fun _ _ bytes =>
      if bytes == [.init 42 none] then some () else none}

def immediateReturn (project : Project) : Memory testLowering testProfile :=
  {(zeroMemory project) with
    signatures := [(Exec.Demo.mainF, ⟨[], some ()⟩)]
    functions := [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩,
      #[⟨⟨0⟩, [], [], .ret (some ⟨(), .literal ⟨[0]⟩⟩), [testOrigin]⟩]⟩)]
    layouts := [(Exec.Demo.mainF, [(storeRoot, ⟨1, 1, .nil⟩)])]}

def erasureSource (project : Project) : MIR testLowering testProfile :=
  {(shadowMIR project) with
    signatures := (immediateReturn project).signatures
    functions := [(Exec.Demo.mainF, [(storeRoot, ())], ⟨⟨0⟩,
      #[⟨⟨0⟩, [], [⟨testOrigin, .bind (ty := ()) ⟨storeRoot, []⟩ (.literal ⟨[]⟩)⟩],
        .ret (some ⟨(), .literal ⟨[0]⟩⟩), []⟩]⟩)]}

def erasureBound : MemoryRegisters erasureLanguage testProfile :=
  {storeInitial with
    instruction := 1
    live := [storeRoot]
    initialized := [storeRoot]
    virtualValues := [(storeRoot, .other ())]}

theorem noInvalidEnding {memory : Memory testLowering testProfile} (wellFormed : memory.TablesWF)
    {fn locals graph} (present : (fn, locals, graph) ∈ memory.functions)
    {block} (inGraph : block ∈ graph.blocks.toList) : block.ending ≠ .invalid := by
  intro invalid
  obtain ⟨_, _, _, signatureMatches⟩ := (wellFormed.2.2.2.2.2.2 fn locals graph present).2.2
  have result := (signatureMatches block inGraph).1
  rw [invalid] at result
  exact result

def backingFits (space : AddrSpace) (base : Nat) : Prop :=
  Mem.Memory.empty.Fits testProfile.memoryTarget (Mem.candidate space base 1 1)

def backingRange (space : AddrSpace) (base : Nat) : Hybrid.Range :=
  ⟨⟨space, base, some ⟨0⟩⟩, 1, 1⟩

def backingBefore (space : AddrSpace) (base : Nat) : MemoryRegisters erasureLanguage testProfile :=
  {storeBefore with
    materialized := [(storeRoot, backingRange space base)]
    bytes := ⟨[(⟨0⟩, Mem.candidate space base 1 1)], 1⟩}

def backingAfter (space : AddrSpace) (base : Nat) (byte : Fin 256 := 42) : MemoryRegisters erasureLanguage testProfile :=
  {backingBefore space base with
    instruction := 2, initialized := [storeRoot]
    bytes := ⟨[(⟨0⟩, {Mem.candidate space base 1 1 with bytes := [.init byte none]})], 1⟩}

end StageInterfaceControls

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms StageInterfaceControls.backingAfter.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.backingBefore.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.backingRange.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.erasureSource.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.immediateReturn.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.shadowMIR.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.storeBefore.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.storeInitial.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.storePlace.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.storeRoot.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.storeValue.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.storingMemory.eq_1
#guard_msgs (drop info) in #print axioms StageInterfaceControls.zeroMemory.eq_1
