import Concrete.Chain.Descriptor

/-!
# The chain witness

`SlotChainProof passes seq` is a kernel-checked witness that every slot of `seq`, in order,
meets its exact expected contract in the registry of `passes`. Its single step constructor
takes the current slot's contract (`RegistrySlot.Contract`) and the witness of the tail, so a
witness for `routeSlots route` names one proof per slot occurrence, in pipeline order.

The expected contract of a stage slot is `Stage.Sound` of its edge, the sealed registry's own
contract. The expected contract of a pass block is the ordered certification of each member
pass (`PassesCertified`). Compatibility between adjacent slots is not taken from the witness:
each slot's input and output invariants are checked against the carrier point invariants
(`Point.Inv`, `RegistrySlot.bridged`), which composition derives for every bundle, including
the boundaries across empty pass blocks.

`SlotChainProof.sound` composes the witness into soundness of the assembled pipeline, and
`SlotChainProof.realize` turns a successful run of the registered route into the realized
handoff at every slot (`SlotSeq.Realizes`), retaining each stage's exact run.
-/

namespace Concrete.Chain

open Concrete.Interfaces Concrete.Contracts ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-! ## Pipeline boundaries -/

/-- The last stage of a nonempty pipeline establishes `J`. An empty pipeline imposes nothing. -/
def PipelineExit : {A B : Type} → Pipeline A B → (B → Prop) → Prop
  | _, _, .done, _ => True
  | _, _, .next edge .done, J => ∀ b, edge.outputInvariant b → J b
  | _, _, .next _ (.next edge rest), J => PipelineExit (.next edge rest) J

/-- A pipeline connects `I` to `J`: an empty pipeline when `I` implies `J`, otherwise when
`I` gives its first stage's input invariant and its last stage establishes `J`. -/
def PipelineBridged : {A B : Type} → (A → Prop) → Pipeline A B → (B → Prop) → Prop
  | _, _, I, .done, J => ∀ x, I x → J x
  | _, _, I, .next edge rest, J =>
    (∀ x, I x → edge.inputInvariant x) ∧ PipelineExit (.next edge rest) J

theorem PipelineBridged.ready {A B : Type} {I : A → Prop} {J : B → Prop} {p : Pipeline A B}
    (h : PipelineBridged I p J) : ∀ x, I x → p.Ready x := by
  cases p with
  | done => intro _ _; trivial
  | next edge rest => exact h.1

private theorem exit_compatible : ∀ {A B C : Type} {J : B → Prop}
    (left : Pipeline A B) (right : Pipeline B C),
      PipelineExit left J → (∀ x, J x → right.Ready x) → left.Compatible right
  | _, _, _, _, .done, _, _, _ => trivial
  | _, _, _, _, .next _ .done, .done, _, _ => trivial
  | _, _, _, _, .next _ .done, .next _ _, exit, ready => fun b out => ready b (exit b out)
  | _, _, _, _, .next _ (.next _ _), .done, _, _ => trivial
  | _, _, _, _, .next _ (.next edge rest), .next after more, exit, ready =>
    exit_compatible (.next edge rest) (.next after more) exit ready

/-- Bridged pipelines meeting at the same invariant are compatible. -/
theorem PipelineBridged.compatible {A B C : Type} {I : A → Prop} {J : B → Prop} {K : C → Prop}
    {left : Pipeline A B} {right : Pipeline B C}
    (hLeft : PipelineBridged I left J) (hRight : PipelineBridged J right K) :
    left.Compatible right := by
  cases left with
  | done => trivial
  | next edge rest => exact exit_compatible _ _ hLeft.2 hRight.ready

private theorem exit_append {C D : Type} {J : C → Prop} {K : D → Prop}
    (right : Pipeline C D) (hRight : PipelineBridged J right K) :
    ∀ {A B R : Type} (edge : Stage A R B) (rest : Pipeline B C), PipelineExit (.next edge rest) J →
      PipelineExit (.next edge (pipelineAppend rest right)) K
  | _, _, _, edge, .done, exit => by
    cases right with
    | done => exact fun b out => hRight b (exit b out)
    | next after more => exact hRight.2
  | _, _, _, _, .next edge rest, exit => exit_append right hRight edge rest exit

/-- Appending bridged pipelines that meet at the same invariant is bridged. -/
theorem PipelineBridged.append {A B C : Type} {I : A → Prop} {J : B → Prop} {K : C → Prop}
    {left : Pipeline A B} {right : Pipeline B C}
    (hLeft : PipelineBridged I left J) (hRight : PipelineBridged J right K) :
    PipelineBridged I (pipelineAppend left right) K := by
  cases left with
  | done =>
    cases right with
    | done => exact fun x hx => hRight x (hLeft x hx)
    | next after more => exact ⟨fun x hx => hRight.1 x (hLeft x hx), hRight.2⟩
  | next edge rest => exact ⟨hLeft.1, exit_append right hRight edge rest hLeft.2⟩

/-! ## Carrier point invariants -/

/-- The invariant every registered stage agrees on at each carrier point. -/
def Point.Inv (slice : Slice) (profile : Profile) : (a : Point) → Carrier slice profile a → Prop
  | .source => fun input => Source.WF input ∧ input.slice = slice
  | .tokens => fun stream =>
    stream.parserView.WF ∧ TokensOrdered stream.parserView ∧ stream.source.slice = slice
  | .parsed => Parsed.ElaborationDomain slice
  | .pending => fun input => input.Ready slice
  | .admitted => Admitted.Valid
  | .prepared => fun input => input.slice = slice ∧ input.WF ∧ input.InFragment
  | .typed => fun input => input.slice = slice ∧ input.UncheckedWF
  | .mir => MIR.HandoffWF (language := sliceLanguage slice)
  | .memory => Memory.HandoffWF (language := sliceLanguage slice)
  | .ssa => MeteredWF (language := sliceLanguage slice) (profile := profile)
  | .bir => BIR.WF (language := sliceLanguage slice)
  | .output => fun _ => True

private theorem foldPasses_bridged {slice : Slice} {profile : Profile} {k : IRPoint}
    (I : At slice profile k → Prop) (hI : ∀ x, I x ↔ At.WF x) :
    ∀ passes : List (IRPass (sliceLoweringLanguage slice) profile k),
      PipelineBridged I (foldPasses (language := sliceLanguage slice) passes) I
  | [] => fun _ h => h
  | [_] => ⟨fun x h => (hI x).mp h, fun x h => (hI x).mpr h⟩
  | _ :: next :: rest =>
    ⟨fun x h => (hI x).mp h, (foldPasses_bridged I hI (next :: rest)).2⟩

private theorem foldMeteredPasses_bridged {slice : Slice} {profile : Profile} :
    ∀ passes : List (MeteredPass (sliceLoweringLanguage slice) profile),
      PipelineBridged (Point.Inv slice profile .ssa)
        (foldMeteredPasses (language := sliceLanguage slice) passes) (Point.Inv slice profile .ssa)
  | [] => fun _ h => h
  | [_] => ⟨fun _ h => h, fun _ h => h⟩
  | _ :: next :: rest => ⟨fun _ h => h, (foldMeteredPasses_bridged (next :: rest)).2⟩

/-- Every slot of every registry connects the invariants of its carrier points. -/
theorem RegistrySlot.bridged {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    {a b : Point} → (slot : RegistrySlot a b) →
      PipelineBridged (Point.Inv slice profile a) (slot.pipeline (registry passes))
        (Point.Inv slice profile b)
  | _, _, .lexer => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .parser => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .elaborator => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .eligibility => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .typing => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .admission => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .lowerCore => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .lowerUnchecked => ⟨fun _ h => h.2, fun _ h => h⟩
  | _, _, .mirPasses => foldPasses_bridged (k := .mir) (Point.Inv slice profile .mir) (fun _ => Iff.rfl) _
  | _, _, .lowerMemory => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .memoryPasses => foldPasses_bridged (k := .memory) (Point.Inv slice profile .memory) (fun _ => Iff.rfl) _
  | _, _, .buildSSA => ⟨fun _ h => h, fun _ h => h⟩
  | _, _, .ssaPasses => foldMeteredPasses_bridged _
  | _, _, .buildBIR => ⟨fun _ h => h.1, fun _ h => h⟩
  | _, _, .birPasses => foldPasses_bridged (k := .bir) (Point.Inv slice profile .bir) (fun _ => Iff.rfl) _
  | _, _, .emit => ⟨fun x h => (passes.emitEntry_inputInvariant x).mpr h, fun _ _ => trivial⟩

/-! ## Expected slot contracts -/

/-- Ordered certification of the passes registered at `k`: each member pass, by its position in
the registered list, is certified at `k` (`PassAt.Certified`). At the MIR, Memory and BIR points
every accepted candidate from a well-formed input satisfies the pass postcondition; at the
metered SSA point the pass also leaves, at every budget, at most the work it received. -/
def PassesCertified {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (k : IRPoint) : Prop :=
  ∀ (i : Nat) (member : i < (passes.passesAt k).length),
    PassAt.Certified (language := sliceLanguage slice) k (passes.passesAt k)[i]

/-- Certification by position is certification of every member. -/
theorem passesCertified_iff_mem {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (k : IRPoint) :
    PassesCertified passes k ↔
      ∀ pass ∈ passes.passesAt k, PassAt.Certified (language := sliceLanguage slice) k pass := by
  constructor
  · intro h pass member
    obtain ⟨i, bound, rfl⟩ := List.getElem_of_mem member
    exact h i bound
  · intro h i bound
    exact h _ (List.getElem_mem bound)

/-- The exact contract each slot must meet: `Stage.Sound` of its edge, or the ordered
certification of its pass block. -/
def RegistrySlot.Contract {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    {a b : Point} (slot : RegistrySlot a b) : Prop :=
  match slot.kind with
  | .stage edge => Stage.Sound passes edge
  | .passes k => PassesCertified passes k

/-- A slot meeting its contract denotes a sound pipeline. -/
theorem RegistrySlot.sound {slice : Slice} {profile : Profile} {passes : Passes slice profile} :
    {a b : Point} → (slot : RegistrySlot a b) → slot.Contract passes →
      (slot.pipeline (registry passes)).Sound
  | _, _, .lexer, h | _, _, .parser, h | _, _, .elaborator, h | _, _, .eligibility, h
  | _, _, .typing, h | _, _, .admission, h | _, _, .lowerCore, h | _, _, .lowerUnchecked, h
  | _, _, .lowerMemory, h | _, _, .buildSSA, h | _, _, .buildBIR, h | _, _, .emit, h =>
    ⟨.last h.1, h.2, trivial⟩
  | _, _, .mirPasses, h | _, _, .memoryPasses, h | _, _, .birPasses, h =>
    ⟨(foldPasses_validated_iff _).mpr ((passesCertified_iff_mem _ _).mp h), foldPasses_trusted _⟩
  | _, _, .ssaPasses, h =>
    ⟨foldMeteredPasses_validated ((passesCertified_iff_mem _ _).mp h), foldMeteredPasses_trusted _⟩

/-! ## The witness -/

/-- A witness that each slot of the sequence, in order, meets its exact contract. -/
inductive SlotChainProof {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    {a b : Point} → SlotSeq a b → Prop where
  | nil {a : Point} : SlotChainProof passes (.nil : SlotSeq a a)
  | cons {a b c : Point} {slot : RegistrySlot a b} {rest : SlotSeq b c} :
      slot.Contract passes → SlotChainProof passes rest → SlotChainProof passes (.cons slot rest)

/-- The witness composes into a sound assembled pipeline between the point invariants. -/
theorem SlotChainProof.assemble_sound {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {a b : Point} {seq : SlotSeq a b}
    (proof : SlotChainProof passes seq) :
    (seq.assemble (registry passes)).Sound ∧
      PipelineBridged (Point.Inv slice profile a) (seq.assemble (registry passes))
        (Point.Inv slice profile b) := by
  induction proof with
  | nil => exact ⟨⟨.done, trivial⟩, fun _ h => h⟩
  | @cons _ _ _ slot _ contract _ ih =>
    have bridged := slot.bridged passes
    exact ⟨pipelineAppend_sound (slot.sound contract) ih.1 (bridged.compatible ih.2),
      bridged.append ih.2⟩

/-- A witness for appended sequences is a witness for each. -/
theorem SlotChainProof.of_append {slice : Slice} {profile : Profile} {passes : Passes slice profile} :
    {a b c : Point} → (first : SlotSeq a b) → {rest : SlotSeq b c} →
      SlotChainProof passes (first.append rest) →
      SlotChainProof passes first ∧ SlotChainProof passes rest
  | _, _, _, .nil, _, proof => ⟨.nil, proof⟩
  | _, _, _, .cons slot first, rest, proof => by
    cases (show SlotChainProof passes (.cons slot (first.append rest)) from proof) with
    | cons contract tail =>
      obtain ⟨before, after⟩ := of_append first tail
      exact ⟨.cons contract before, after⟩

/-- A route's witness is a witness for its slots before the emitter, with the emitter's contract. -/
theorem SlotChainProof.before_emit {slice : Slice} {profile : Profile} {passes : Passes slice profile}
    {route : Route} (proof : SlotChainProof passes (routeSlots route)) :
    SlotChainProof passes (birSlots route) ∧ Stage.Sound passes .emit := by
  rw [routeSlots_eq] at proof
  obtain ⟨before, emit⟩ := SlotChainProof.of_append _ proof
  cases emit with
  | cons contract _ => exact ⟨before, contract⟩

/-! ## Realized handoffs -/

/-- A run realized slot by slot: each slot's pipeline corresponds from the value it receives
to the exact value it hands to the next slot. -/
def SlotSeq.Realizes {slice : Slice} {profile : Profile} (r : Registry slice profile) :
    {a b : Point} → SlotSeq a b → Carrier slice profile a → Carrier slice profile b → Prop
  | _, _, .nil, x, y => x = y
  | _, _, .cons slot rest, x, z => ∃ y, (slot.pipeline r).Corresponds x y ∧ rest.Realizes r y z

theorem SlotSeq.corresponds_iff {slice : Slice} {profile : Profile} (r : Registry slice profile) :
    {a b : Point} → (seq : SlotSeq a b) → (x : Carrier slice profile a) →
      (z : Carrier slice profile b) →
      ((seq.assemble r).Corresponds x z ↔ seq.Realizes r x z)
  | _, _, .nil, _, _ => Iff.rfl
  | _, _, .cons slot rest, x, z => by
    simp only [SlotSeq.assemble, SlotSeq.Realizes]
    rw [pipelineAppend_corresponds]
    exact exists_congr fun y => and_congr Iff.rfl (corresponds_iff r rest y z)

/-- **Realize a slot sequence.** A witness for any slot sequence turns a successful run of its
assembled pipeline from a ready input into the realized handoff at every slot. -/
theorem SlotChainProof.realize_assembled {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {a b : Point} {seq : SlotSeq a b}
    (proof : SlotChainProof passes seq) {input : Carrier slice profile a}
    {output : Carrier slice profile b} (ready : (seq.assemble (registry passes)).Ready input)
    (ran : (seq.assemble (registry passes)).run input = .ok output) :
    seq.Realizes (registry passes) input output :=
  (SlotSeq.corresponds_iff _ _ _ _).mp
    (Pipeline.compose proof.assemble_sound.1.1 proof.assemble_sound.1.2 ready ran)

/-- **Realize the chain.** A witness for a route's slot sequence turns every successful run
of the registered route from a ready input into the realized handoff at every slot. -/
theorem SlotChainProof.realize {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {route : Route}
    (proof : SlotChainProof passes (routeSlots route)) {input : Source}
    {output : BackendOutput profile}
    (ready : (Registry.pipeline passes route).Ready input)
    (ran : (Registry.pipeline passes route).run input = .ok output) :
    (routeSlots route).Realizes (registry passes) input output := by
  apply proof.realize_assembled
  · rw [assemble_routeSlots]; exact ready
  · rw [assemble_routeSlots]; exact ran

/-- A realized route hands the emitter the BIR its prefix realizes. -/
theorem realizes_bir {slice : Slice} {profile : Profile} {r : Registry slice profile}
    {route : Route} {input : Source} {output : BackendOutput profile}
    (realized : (routeSlots route).Realizes r input output) :
    ∃ bir, (birSlots route).Realizes r input bir ∧ emitSlots.Realizes r bir output := by
  have corresponds := (SlotSeq.corresponds_iff r _ _ _).mpr realized
  rw [routeSlots_eq, SlotSeq.assemble_append, pipelineAppend_corresponds] at corresponds
  obtain ⟨bir, first, last⟩ := corresponds
  exact ⟨bir, (SlotSeq.corresponds_iff r _ _ _).mp first, (SlotSeq.corresponds_iff r _ _ _).mp last⟩

/-- A route runs to an output exactly when its slots before the emitter run to a BIR that the
emitter maps to that output. -/
theorem run_bir_iff {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (input : Source) (output : BackendOutput profile) :
    (Registry.pipeline passes route).run input = .ok output ↔
      ∃ bir, ((birSlots route).assemble (registry passes)).run input = .ok bir ∧
        (registry passes).emit.run bir = .ok output := by
  change (Registry.pipeline passes route).pipeline.run input = _ ↔ _
  rw [← assemble_routeSlots, routeSlots_eq, SlotSeq.assemble_append, pipelineAppend_run_ok_iff]
  refine exists_congr fun bir => and_congr Iff.rfl ?_
  simp only [emitSlots, SlotSeq.assemble, RegistrySlot.pipeline, pipelineAppend, Pipeline.run]
  split
  · rename_i failed
    exact ⟨nofun, fun emitted => nomatch failed.symm.trans emitted⟩
  · rename_i emitted
    exact ⟨fun last => emitted.trans (congrArg _ (Except.ok.inj last)),
      fun last => congrArg _ (Except.ok.inj (emitted.symm.trans last))⟩

/-- **Realize the chain up to its BIR.** A witness for the route's slots before the emitter
realizes their run from a ready input, whatever the emitter's contract is. -/
theorem SlotChainProof.realize_bir {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {route : Route}
    (proof : SlotChainProof passes (birSlots route)) {input : Source}
    {bir : BIR (sliceLoweringLanguage slice) profile}
    (ready : (Registry.pipeline passes route).Ready input)
    (ran : ((birSlots route).assemble (registry passes)).run input = .ok bir) :
    (birSlots route).Realizes (registry passes) input bir :=
  proof.realize_assembled (by cases route <;> exact ready) ran

/-- The route's entry invariant is the source point invariant. -/
theorem ready_iff {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) :
    (Registry.pipeline passes route).Ready input ↔ Point.Inv slice profile .source input := by
  cases route <;> exact Iff.rfl

-- A nonempty pass block: a metered SSA pass that declines and spends nothing certifies, and its
-- block is a stage, not `.done`.
example {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    let declining : Passes slice profile :=
      { passes with passesAt := fun
          | .ssa => [fun _ budget => (none, budget)]
          | k => passes.passesAt k }
    RegistrySlot.Contract declining .ssaPasses ∧
      ∃ edge : Stage (Carrier slice profile .ssa) StageFailure (Carrier slice profile .ssa),
        (RegistrySlot.ssaPasses.pipeline (registry declining)) = .next edge .done := by
  intro declining
  refine ⟨(passesCertified_iff_mem _ _).mpr fun _ member => ?_, _, rfl⟩
  simp only [declining, List.mem_singleton] at member
  subst member
  exact fun _ budget => ⟨Nat.le_refl budget, fun _ _ _ declined => nomatch declined⟩

end Concrete.Chain
