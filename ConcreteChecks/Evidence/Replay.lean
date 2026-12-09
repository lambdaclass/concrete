import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

/-!
# Kernel replay controls (R-0743 step 7d.4)

The kernel evaluates the producer and the checked term on the answer program
(`tests/slice0/answer.con`, `fn main() -> u8 { return 20 + 22; }`), for the CLI's registered
checked LCB claim on the verified path (`aarch64-macos`), where the kernel re-derives the body
assembly itself.

Every value the kernel can derive comes from the producer route: the claim from the registration,
the run from the registered instance (through the certified sparse parse), the published body from
the in-process assembler on that run, and the receipt from `Produce.lcbReceipt`. The values the
kernel cannot derive are the replay environment's and are fixed here: the compiler and
specification digests (`P_replay_identity`), the native object, link-input and executable digests
(compiled hashing), and the published `lcb_rt.s`, which is the pinned backend's runtime lowering
and which the kernel does not evaluate (`Concrete.Evidence.Replay`, header); it is held at the
empty file, since replay binds it only through its recorded digest, and
`Produce.lcbReceipt_check` covers every value of each.

The kernel evaluates the producer here (36 s, 12 GB on the answer program, measured in round 5);
replay's acceptance follows from `Produce.lcbReceipt_check`. The negative controls are stated for
every input or decided on the produced graph, each refused by exactly the check it targets.
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing it is not
given (replay of a driver-attested receipt reads no evidence). -/
private def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

private def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

/-- The claim the registration records for the checked LCB key. -/
private def claim : Driver.ClaimId :=
  ((registry.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

/-- The production LCB profile on `aarch64-macos`, with no tool pins (replay does not read them). -/
private def profile : ImageTheorem.Profile :=
  ⟨.aarch64Macos, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- The body `concrete build` publishes for the run: the in-process assembly of the registered
run's output. -/
private def bodyFile : ByteArray :=
  match Driver.selectClaim registry (Replay.claimKey claim) ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) (Replay.claimKey claim).route
        (Sanity.answerInput.stageSourceFor (Replay.claimKey claim).slice) with
    | some (.ok c) =>
      match Backend.EmitLCB.assemble c.output with
      | .ok assembly => assembly.toUTF8
      | .error _ => .empty
    | _ => .empty
  | .error _ => .empty

/-- The verifier's inputs, receipt bytes excepted. -/
private def inputs : Replay.Inputs :=
  ⟨[], Sanity.answerInput, none, bodyFile, .empty, Digest.of .compiler "fixture compiler".toUTF8,
    Digest.of .spec "fixture specification".toUTF8, [], ["fixture execution trust"],
    ⟨Digest.of .objectFile "body object".toUTF8, Digest.of .objectFile "runtime object".toUTF8,
      [Digest.of .linkInput "body object".toUTF8, Digest.of .linkInput "runtime object".toUTF8],
      Digest.of .executable "executable".toUTF8⟩⟩

set_option maxRecDepth 100000

-- The registration records a claim for the key.
example : ((registry.claims key).map (·.claim)).isSome = true := by decide +kernel

-- The run assembles: the published body is not the empty fallback.
example : bodyFile.size ≠ 0 := by decide +kernel

/-- The kernel evaluates the producer on the run: it records a receipt. -/
private theorem produced : (Produce.lcbReceipt registry claim profile [] inputs).isSome = true := by
  decide +kernel

/-- The produced receipt. -/
private def receipt : Receipt := (Produce.lcbReceipt registry claim profile [] inputs).get produced

/-- The verifier's inputs with the receipt file `r` encodes. -/
private def withReceipt (i : Replay.Inputs) (r : Receipt) : Replay.Inputs :=
  { i with receipt := Records.receiptFile.encode r }

/-- **Positive replay.** The checked term accepts the produced receipt file of the answer program
(`Produce.lcbReceipt_check` on the kernel's evaluation of the producer). The kernel's direct
evaluation of `Replay.check` on it is not run here: hashing payloads the kernel computes costs more
than 21 GB (`Concrete.Evidence.Codecs`, "Cost"). -/
example : Replay.check registry (withReceipt inputs receipt) = true :=
  Produce.lcbReceipt_check (Option.some_get produced).symm

/-- The produced graph with the final image depending on one open premise fewer. -/
private def droppedGraph (path : LoweringPath) : List EvidenceNode :=
  (Produce.graph path).map fun node =>
    if node.obligation = .finalImage then { node with dependencies := node.dependencies.drop 1 } else node

-- The decided graph checks refuse a final image that omits a dependency, on both LCB paths; the
-- facts are those of the produced graph, so only the dependency check can refuse it.
example : ∀ path ∈ [LoweringPath.lcbVerified, .lcbCompatibility],
    factsFromEvidence (droppedGraph path) = factsFromEvidence (Produce.graph path) ∧
    ¬ GraphChecks [] (droppedGraph path) (factsFromEvidence ([] ++ Produce.graph path)) path.premises
      .driverAttested path := by
  decide

/-- A replay environment whose replay commands are not the ones a receipt records refuses that
receipt's file, for every registry, receipt and other input. -/
example (registry : ClaimRegistry) (i : Replay.Inputs) (r : Receipt)
    (commands : List ReplayCommand) (other : commands ≠ r.replay) :
    Replay.check registry { withReceipt i r with commands } = false := by
  cases passed : Replay.check registry { withReceipt i r with commands } with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, _, _, _, _, _, _, checks⟩ := Replay.check_sound passed
    have same : r' = r := by
      have := (Wire.Codec.readWithin_eq_some_iff Records.receiptFile).1 decoded
      exact Option.some.inj ((Records.receiptFile.read_encode r').symm.trans
        (this.1 ▸ Records.receiptFile.read_encode r))
    subst same
    exact absurd checks.2.2.1.symm other

end ConcreteChecks.Evidence.Replay
