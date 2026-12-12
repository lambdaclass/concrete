import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd

/-!
# Reference statements of slice 0's final roots (ROADMAP R-0762)

What `lake comparator` holds each published root to: the root's name and its statement, the
proposition of `Concrete/Premises/Statements.lean` the premise catalog names for it. The imports are
`Concrete.FinalRoots`'s, in the same order, so the two environments load the same modules alike.

The statements cannot be trusted from the checkout alone: a definition they name could be weakened
in the checkout, and the reference and the roots would then agree on the weakened text.
`reference.golden`, next to this file, pins them independently of the checkout: every declaration
of their statement closure (the two statements, the axioms, the comparator's primitive constants
and every definition, inductive type and theorem statement those name, transitively;
scripts/proofs/theorems.lean, PROOF_MODE=statements), one line each, and the SHA-256 of all of
them in the kernel's view. `scripts/proofs/final_roots.lean` recomputes it from this module's
environment and refuses any difference; its `--update` rewrites the golden, and a change to that
file is a change to what slice 0 publishes, reviewed as one, apart from any proof.

The two statements, as they read when unfolded, are restated below and checked against the
catalog's constants by `rfl`; the golden pins every definition they name.

The proofs are the producer's, the theorems the catalog names (as `Concrete.FinalRoots` uses them);
the comparator reads only the statements of the theorems it judges. `final_roots.lean` elaborates
this file with warnings as errors, outside the sandbox (it is the trusted side of the judgment),
exports it with the toolchain's `leanexport` and hands the export to `lake comparator
--challenge-from-export`.
-/

theorem Concrete.FinalRoots.slice0_source_to_lcb : Concrete.Premises.Slice0SourceToLCB :=
  Concrete.Slice0EndToEnd.registered_refines

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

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

end Concrete.Premises
