import Concrete.Driver.Bytes
import Concrete.Driver.Refines

/-!
# The slice-0 roots over the bytes `concrete build` reads

`bytes_refines` and `bytes_refines_llvm` restate the driver theorems (`run_refines`,
`run_refines_llvm`) with the bytes one `concrete build` reads as their input (`BuildBytes`): the
`SOURCE` argument's bytes, the root manifest's bytes or its absence, and the source file's bytes.
Their hypothesis is the success of the run on those bytes (`BuildBytes.run`), which admits the
path, resolves the manifest and loads the file inside the proof; their conclusion names the
admitted path, the manifest's resolution (which fixes the profile's SSA work limit and image stack
budget) and the single-file project the path and the file's bytes denote (`BuildBytes.project`), so no loaded
`Source` is taken from the caller.

The step from the bytes to the loaded source is `BuildBytes.run_ok`, a theorem: no catalog premise
enters between the bytes and the existing chain. `concrete build` loads through the same
definition (`BuildBytes.loadVia` with the CLI's reads, `BuildBytes.loadCli_reads`). What stays
outside Lean is that the argument string is the argument the user passed and that the CLI's reads return the files'
contents, which the catalog's `P_lean_runtime` names (`Concrete.Driver.Bytes`).
-/

namespace Concrete.Driver

open Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition
open ConcreteSpec.Core (SourcePath)
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- **Slice 0 bytes-to-LCB theorem.** Every successful run of either Slice 0 route of the
production bundle from the bytes one `concrete build` reads, at the LCB production profile on
`target` whose SSA work limit and image stack budget the manifest's resolution selects, admitted the `SOURCE` argument's
bytes as `path`, a path naming a `.con` file, mapped the manifest's bytes to the run's resolution
(`Project.resolve`), and has `run_refines`'s conclusion on the stage source of `path` and the source file's bytes: the
exact lexer and parser runs with their registered lexical and grammar judgments, the decoded
surface program, its safety and behavioral refinement by the emitted LCB output
(`SourceLCBRefines`, as in `Slice0EndToEnd.registered_refines`). -/
theorem bytes_refines {target : Backend.LCB.Target} (route : Route) (bytes : BuildBytes)
    {resolution : Project.Resolution}
    {output : LCBInput (productionProfile .lcb target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings))}
    (ran : bytes.run .lcb route target = .ok ⟨resolution, output⟩) :
    ∃ path,
      SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      conFile path = true ∧
      Project.resolve bytes.manifest = .ok resolution ∧
      ∃ stream ast tree program,
        (registry (production (productionProfile .lcb target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings)))).lexer.run
          (bytes.stageSource path) = .ok stream ∧
        Lexes (bytes.stageSource path) stream ∧
        (registry (production (productionProfile .lcb target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings)))).parser.run
          stream = .ok ast ∧
        ParsesWith (sliceParser slice0) stream.parserView ast ∧
        cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
        Concrete.Elab.surfaceProgram tree = some program ∧
        Slice0EndToEnd.SourceLCBRefines (bytes.stageSource path).project program output := by
  obtain ⟨path, parsed, con, resolved, run⟩ := BuildBytes.run_ok ran
  exact ⟨path, parsed, con, resolved, run_refines route run⟩

/-- **Slice 0 bytes-to-LLVM theorem.** Under the exact printer premise of the production bundle at
the LLVM production profile the manifest's resolution selects, every successful run of either
Slice 0 route from the bytes one `concrete build` reads admitted the `SOURCE` argument's bytes as
`path`, a path naming a `.con` file, mapped the manifest's bytes to the run's resolution
(`Project.resolve`), and has `run_refines_llvm`'s conclusion on the stage source of `path` and the
source file's bytes: the exact lexer and parser runs with their registered judgments, the decoded
surface program, its safety and refinement by the exact component and launcher bytes of the output
(`SourceLLVMRefines`). The printer premise is stated at the profile the manifest selects, so it
does not quantify over the bytes. -/
theorem bytes_refines_llvm {target : Backend.LCB.Target} (route : Route) (bytes : BuildBytes)
    {resolution : Project.Resolution}
    {output : LLVMInput (productionProfile .llvm target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings))}
    (print : Premises.P_registered_print
      (production (productionProfile .llvm target (ssaWorkOf resolution.settings) (imageStackBytesOf resolution.settings))))
    (ran : bytes.run .llvm route target = .ok ⟨resolution, output⟩) :
    ∃ path,
      SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      conFile path = true ∧
      Project.resolve bytes.manifest = .ok resolution ∧
      ∃ stream ast tree program,
        (registry (production (productionProfile .llvm target (ssaWorkOf resolution.settings)
          (imageStackBytesOf resolution.settings)))).lexer.run
          (bytes.stageSource path) = .ok stream ∧
        Lexes (bytes.stageSource path) stream ∧
        (registry (production (productionProfile .llvm target (ssaWorkOf resolution.settings)
          (imageStackBytesOf resolution.settings)))).parser.run
          stream = .ok ast ∧
        ParsesWith (sliceParser slice0) stream.parserView ast ∧
        cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
        Concrete.Elab.surfaceProgram tree = some program ∧
        Slice0EndToEnd.SourceLLVMRefines (bytes.stageSource path).project program output := by
  obtain ⟨path, parsed, con, resolved, run⟩ := BuildBytes.run_ok ran
  exact ⟨path, parsed, con, resolved, run_refines_llvm route print run⟩

end Concrete.Driver
