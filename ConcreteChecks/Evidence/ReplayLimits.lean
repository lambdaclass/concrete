import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

/-!
# Replay-level controls of the record limits (R-0743 step 7d.4)

Each checked term is its record limits and the same checks of the record read without them
(`Replay.check_eq_within`, `Replay.checkLLVM_eq_within`, `Replay.checkRefusal_eq_within`). These
controls show that the limits are what refuses: each is a receipt the guard-free term
(`Replay.checkWith Records.receiptFile.read`) accepts, recorded on the registered run by the producer
without its guards (`Produce.lcbRecord`), whose file the checked term refuses one past a bound and
accepts at it. A replay that decoded without the guard would accept the receipt past the bound,
so each control fails.

The receipts are recorded on the answer program's registered checked run at a production LCB
profile of `x86_64-linux`, the compatibility path, where replay assembles no body; that the
guard-free term accepts each is `Produce.lcbRecord_checkWith`, and the kernel evaluates the run, the
record and the limits.

* **Width** (numbers of at most ten LEB128 bytes): the recorded BIR slot bound, which the run reads
  only as an upper bound on the frame (`Certificate.InstanceRunAt`), at `2 ^ 70 - 1` (ten bytes) and
  `2 ^ 70` (eleven).
* **Count** (at most `2 ^ 16` children per node): the execution-trust list the environment and the
  receipt carry, with `2 ^ 16` and `2 ^ 16 + 1` entries.
* **Length** (at most 1 MiB): every file longer than the magic and 1 MiB is refused by all three
  terms, for every input (below); the boundary itself, accepted at exactly 1 MiB of tree and
  refused one byte past it, is `ConcreteChecks.Evidence.Codecs`'s, stated by `Tree.within_bytes`
  and `Tree.within_of_long` at the record limits, since the kernel's evaluation of a 1 MiB record
  costs about two minutes and 23 GB (measured, round 7).
* **Depth** (at most 64 nested nodes): no receipt or refusal certificate nests nodes that deep (the
  schema's deepest path is a handful of levels), so no record the guard-free term accepts is past
  the bound, and no replay-level control can show the depth bound refusing; it bounds the decoder's
  work on hostile input only. Its controls at the bound are `ConcreteChecks.Evidence.Codecs`'s, on
  the limits themselves.
-/

namespace ConcreteChecks.Evidence.ReplayLimits

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing. -/
private def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

private def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

/-- The claim the registration records for the checked LCB key. -/
private def claim : Driver.ClaimId :=
  ((registry.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

private def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

private def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5], fixture .executable 7⟩

/-- The verifier's inputs on `x86_64-linux` in single-file mode, with execution-trust list `trust`. -/
private def build (trust : List String) : Replay.BuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, .checked, .x86_64Linux, Sanity.answerInput, none, .empty, .empty,
    ⟨fixture .compiler 1, fixture .spec 2, [], trust⟩, native⟩

/-- The production LCB profile on `x86_64-linux` recording the BIR slot bound `slots`. -/
private def profile (slots : Nat) : ImageTheorem.Profile :=
  ⟨.x86_64Linux, slots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- What the producer without its guards records on the registered run at `p`. -/
private def recordOn (i : Replay.BuildInputs) (p : ImageTheorem.Profile) : Option Receipt :=
  match Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile p, rfl⟩ claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
        (i.input.stageSourceFor i.slice) with
    | some (.ok c) => Produce.lcbRecord i claim p [] c.bir c.output
    | _ => none
  | .error _ => none

/-- The claim is in the library's record format. -/
private theorem claim_format : claim.format = Records.format := by decide +kernel

/-- **On a record of `recordOn` at a profile of the verifier's compatibility-path target and the
project's SSA work limit, the checked term is exactly the record limits**: the guard-free term
accepts it (`Produce.lcbRecord_checkWith`, with no body assembled), and the checked term is the
limits and the guard-free term (`Replay.check_eq_within`). -/
private theorem recordOn_check {i : Replay.BuildInputs} {p : ImageTheorem.Profile}
    (target : p.target = i.target) (compat : lcbPath i.target = .lcbCompatibility)
    (work : (manifestSelection i.manifest).map (·.2.2) = some p.maxSSAWork) :
    (recordOn i p).map (fun r => Replay.checkWith Records.receiptFile.read registry
        ⟨i, Records.receiptFile.encode r⟩) = (recordOn i p).map (fun _ => true) ∧
      (recordOn i p).map (fun r => Replay.check registry ⟨i, Records.receiptFile.encode r⟩) =
        (recordOn i p).map (fun r => Records.within (Records.receiptFile.encode r)) := by
  have accepted : ∀ r, recordOn i p = some r →
      Replay.checkWith Records.receiptFile.read registry ⟨i, Records.receiptFile.encode r⟩ = true := by
    intro r recorded
    unfold recordOn at recorded
    split at recorded
    · rename_i sel selected
      split at recorded
      · rename_i c sparse
        rw [Produce.lcbRecord_checkWith selected sparse target claim_format work recorded]
        simp [Replay.kernelBody, compat]
      · cases recorded
    · cases recorded
  cases recorded : recordOn i p with
  | none => exact ⟨rfl, rfl⟩
  | some r =>
    refine ⟨by simp [accepted r recorded], ?_⟩
    simp only [Option.map_some, Replay.check_eq_within]
    rw [accepted r recorded, Bool.and_true]

set_option maxRecDepth 100000

/-! ## Width -/

private def trust : List String := ["fixture execution trust"]

-- At ten LEB128 bytes the receipt is within the limits and replay accepts it; at eleven the
-- guard-free term still accepts it and replay refuses it.
example : (recordOn (build trust) (profile (2 ^ 70 - 1))).map (fun r => Replay.check registry
      ⟨build trust, Records.receiptFile.encode r⟩) = some true ∧
    (recordOn (build trust) (profile (2 ^ 70))).map (fun r => Replay.checkWith Records.receiptFile.read
      registry ⟨build trust, Records.receiptFile.encode r⟩) = some true ∧
    (recordOn (build trust) (profile (2 ^ 70))).map (fun r => Replay.check registry
      ⟨build trust, Records.receiptFile.encode r⟩) = some false := by
  obtain ⟨_, atBound⟩ := recordOn_check (i := build trust) (p := profile (2 ^ 70 - 1)) rfl rfl rfl
  obtain ⟨past, past'⟩ := recordOn_check (i := build trust) (p := profile (2 ^ 70)) rfl rfl rfl
  rw [atBound, past, past']
  decide +kernel

/-! ## Count -/

-- With `2 ^ 16` execution-trust entries the receipt is within the limits and replay accepts it;
-- with `2 ^ 16 + 1` the guard-free term still accepts it and replay refuses it.
example : (recordOn (build (List.replicate (2 ^ 16) "")) (profile Driver.productionBIRSlots)).map
      (fun r => Replay.check registry ⟨build (List.replicate (2 ^ 16) ""), Records.receiptFile.encode r⟩) =
      some true ∧
    (recordOn (build (List.replicate (2 ^ 16 + 1) "")) (profile Driver.productionBIRSlots)).map
      (fun r => Replay.checkWith Records.receiptFile.read registry
        ⟨build (List.replicate (2 ^ 16 + 1) ""), Records.receiptFile.encode r⟩) = some true ∧
    (recordOn (build (List.replicate (2 ^ 16 + 1) "")) (profile Driver.productionBIRSlots)).map
      (fun r => Replay.check registry ⟨build (List.replicate (2 ^ 16 + 1) ""), Records.receiptFile.encode r⟩) =
      some false := by
  obtain ⟨_, atBound⟩ := recordOn_check (i := build (List.replicate (2 ^ 16) ""))
    (p := profile Driver.productionBIRSlots) rfl rfl rfl
  obtain ⟨past, past'⟩ := recordOn_check (i := build (List.replicate (2 ^ 16 + 1) ""))
    (p := profile Driver.productionBIRSlots) rfl rfl rfl
  rw [atBound, past, past']
  set_option maxHeartbeats 0 in decide +kernel

/-! ## Length -/

/-- A file longer than the magic and 1 MiB is past the record limits. -/
private theorem within_long {file : List UInt8} (long : Codecs.magic.length + 2 ^ 20 < file.length) :
    Records.within file = false := by
  unfold Records.within
  exact Wire.Tree.within_of_long (by simp only [List.length_drop, Codecs.recordLimits]; omega)

-- Every receipt file longer than the magic and 1 MiB is refused by the LCB and LLVM terms, and every
-- refusal-certificate file by the refusal term, for every registry and input.
example (registry : ClaimRegistry) (i : Replay.Inputs)
    (long : Codecs.magic.length + 2 ^ 20 < i.receipt.length) : Replay.check registry i = false := by
  rw [Replay.check_eq_within, within_long long, Bool.false_and]

example (registry : ClaimRegistry) (i : Replay.LLVMInputs)
    (long : Codecs.magic.length + 2 ^ 20 < i.receipt.length) : Replay.checkLLVM registry i = false := by
  rw [Replay.checkLLVM_eq_within, within_long long, Bool.false_and]

example (i : Replay.RefusalInputs) (long : Codecs.magic.length + 2 ^ 20 < i.file.length) :
    Replay.checkRefusal i = false := by
  rw [Replay.checkRefusal_eq_within, within_long long, Bool.false_and]

end ConcreteChecks.Evidence.ReplayLimits
