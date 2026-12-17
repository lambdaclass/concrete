import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd
import Concrete.Driver.BytesRefines

/-!
# Reference statements of slice 0's final roots (ROADMAP R-0762)

What `lake comparator` holds each published root to: the root's name and its statement, the
proposition of `Concrete/Premises/Statements.lean` the premise catalog names for it (for the end
theorem's root, the byte statement of the registered chain whose byte root it is). The imports are
`Concrete.FinalRoots`'s, in the same order, so the two environments load the same modules alike.

The statements cannot be trusted from the checkout alone: a definition they name could be weakened
in the checkout, and the reference and the roots would then agree on the weakened text.
`reference.golden`, next to this file, pins them independently of the checkout: every declaration
of their statement closure (the five statements, the axioms, the comparator's primitive constants
and every definition, inductive type and theorem statement those name, transitively;
scripts/proofs/theorems.lean, PROOF_MODE=statements), one line each, and the SHA-256 of all of
them in the kernel's view. `scripts/proofs/final_roots.lean` recomputes it from this module's
environment and refuses any difference; its `--update` rewrites the golden, and a change to that
file is a change to what slice 0 publishes, reviewed as one, apart from any proof.

The five statements, as they read when unfolded, are restated below and checked against the
catalog's constants by `rfl`; the golden pins every definition they name.

The proofs are the producer's, the theorems the catalog and the chain name (as `Concrete.FinalRoots`
uses them);
the comparator reads only the statements of the theorems it judges. `final_roots.lean` elaborates
this file with warnings as errors, outside the sandbox (it is the trusted side of the judgment),
exports it with the toolchain's `leanexport` and hands the export to `lake comparator
--challenge-from-export`.
-/

theorem Concrete.FinalRoots.slice0_source_to_lcb : Concrete.Premises.Slice0SourceToLCB :=
  Concrete.Slice0EndToEnd.registered_refines

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

theorem Concrete.FinalRoots.slice0_source_to_llvm : Concrete.Premises.Slice0SourceToLLVM :=
  Concrete.Slice0EndToEnd.registered_refines_llvm

theorem Concrete.FinalRoots.slice0_source_to_llvm_image : Concrete.Premises.Slice0LLVMImage :=
  Concrete.Slice0EndToEnd.registered_llvm_image

theorem Concrete.FinalRoots.slice0_source_to_lcb_bytes : Concrete.Premises.Slice0BytesToLCB :=
  Concrete.Driver.bytes_refines

namespace Concrete.Premises

open ImageTheorem Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- `slice0_source_to_lcb` states: every successful run of either Slice 0 route of the reference
registry bundle on an LCB profile lexes and parses its input by the exact lexer and parser runs,
elaborates it to a source program, and that program is safe and refined by the emitted LCB output
(`Concrete.Slice0EndToEnd.SourceLCBRefines`). -/
example : Slice0SourceToLCB =
    ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
      {input : Source}
      {output : LCBInput (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)},
      (Registry.pipeline (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) route).run input =
          .ok output →
      ∃ stream ast tree program,
        (registry (Concrete.Slice0EndToEnd.passes
          (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).lexer.run input =
            .ok stream ∧
        Lexes input stream ∧
        (registry (Concrete.Slice0EndToEnd.passes
          (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).parser.run stream =
            .ok ast ∧
        ParsesWith (sliceParser slice0) stream.parserView ast ∧
        cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
        Concrete.Elab.surfaceProgram tree = some program ∧
        Concrete.Slice0EndToEnd.SourceLCBRefines input.project program output := rfl

/-- `slice0_source_to_lcb_image` states: on every route and native profile, every native run of
the production bundle's LCB output satisfies the output-to-image statement
(`Concrete.Premises.LCBOutputImage`, conditional on the named LCB-path premises it carries). -/
example : Slice0LCBImage =
    ∀ (route : Route) (profile : ImageTheorem.Profile)
      (run : NativeRun .lcb Concrete.Slice0EndToEnd.passes route profile),
      LCBOutputImage Concrete.Slice0EndToEnd.passes route profile run := rfl

/-- `slice0_source_to_llvm` states: under the printer premise of the production bundle, every
successful run of either Slice 0 route of it on an LLVM profile lexes and parses its input by the
exact lexer and parser runs, elaborates it to a source program, and that program is safe and refined
by the bytes of the emitted component and launcher modules, as the opaque `llvmBehaviors` interprets
them (`Concrete.Slice0EndToEnd.SourceLLVMRefines`). -/
example : Slice0SourceToLLVM =
    ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
      {input : Source}
      {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)},
      P_registered_print (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) →
      (Registry.pipeline (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route).run input =
          .ok output →
      ∃ stream ast tree program,
        (registry (Concrete.Slice0EndToEnd.passes
          (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))).lexer.run input =
            .ok stream ∧
        Lexes input stream ∧
        (registry (Concrete.Slice0EndToEnd.passes
          (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))).parser.run stream =
            .ok ast ∧
        ParsesWith (sliceParser slice0) stream.parserView ast ∧
        cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
        Concrete.Elab.surfaceProgram tree = some program ∧
        Concrete.Slice0EndToEnd.SourceLLVMRefines input.project program output := rfl

/-- `slice0_source_to_llvm_image` states: on every route and native profile, under the printer
premise, every build whose handoff consumes the exact module pair of a run of the production bundle,
and satisfies the named LLVM-path premises at it, yields an image the source program corresponds with
(`Concrete.Chain.SourceImage`). -/
example : Slice0LLVMImage =
    ∀ (route : Route) (profile : ImageTheorem.Profile)
      (run : NativeRun .llvm Concrete.Slice0EndToEnd.passes route profile),
      P_registered_print (Concrete.Slice0EndToEnd.passes (nativeProfile .llvm profile)) →
      ∀ {Env : Type} {platform : ImageTheorem.TargetReference Env profile.target}
        (n : ImageTheorem.NativeModels Env profile platform) (tools : ImageTheorem.NativeTools)
        (resolve : ImageTheorem.ToolResolver) (build : RegistryLLVMBuild),
        RegistryLLVMHandoffs profile tools resolve run.llvm build →
        RegistryLLVMPremises n run.llvm build →
        Chain.SourceImage n (Concrete.Slice0EndToEnd.passes (nativeProfile .llvm profile)) run.input
          build.image := rfl

/-- `slice0_source_to_lcb_bytes` states: every successful run of either Slice 0 route of the
production bundle from the bytes one `concrete build` reads, at the LCB production profile the
resolved manifest selects, admitted the argument's bytes as a path naming a `.con` file, resolved
the manifest's bytes to the run's resolution, and has the source-to-LCB conclusion on the stage
source of that path and the file's bytes. -/
example : Slice0BytesToLCB =
    ∀ {target : Backend.LCB.Target} (route : Route) (bytes : Driver.BuildBytes)
      {resolution : Driver.Project.Resolution}
      {output : LCBInput (Driver.productionProfile .lcb target (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings))},
      bytes.run .lcb route target = .ok ⟨resolution, output⟩ →
      ∃ path,
        ConcreteSpec.Core.SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
        Driver.conFile path = true ∧
        Driver.Project.resolve bytes.manifest = .ok resolution ∧
        ∃ stream ast tree program,
          (registry (Driver.production (Driver.productionProfile .lcb target
            (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings)))).lexer.run (bytes.stageSource path) = .ok stream ∧
          Lexes (bytes.stageSource path) stream ∧
          (registry (Driver.production (Driver.productionProfile .lcb target
            (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings)))).parser.run stream = .ok ast ∧
          ParsesWith (sliceParser slice0) stream.parserView ast ∧
          cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
          Concrete.Elab.surfaceProgram tree = some program ∧
          Concrete.Slice0EndToEnd.SourceLCBRefines (bytes.stageSource path).project program output := rfl

end Concrete.Premises
