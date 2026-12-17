import Concrete.Theorem
import Concrete.Slice0EndToEnd
import Concrete.Chain.Native
import Concrete.Driver.Registry
import Concrete.Driver.Bytes

/-!
# The registered claim statements

The fixed propositions the registered chains are bound to (`Concrete.Driver.Slice0Registration`):
the public source-to-LCB and source-to-LLVM statements, their driver and byte restatements, and the
production bundle's image steps. The native continuation's statements, over one run of a
registered bundle, are in `Concrete.Chain.Native`, below the chain composer that states them.
They are stated independently of the proofs; the theorem-chain gate checks each registered root
against its statement and each gap against its own contract.
-/

namespace Concrete.Premises

open ImageTheorem Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- Source safety and behavioral refinement by the emitted LCB output for every
successful run of either Slice 0 route of the reference registry bundle on an LCB
profile, with the exact lexer and parser runs that produce the source program. The
shipped `concrete build` runs the checked route of this bundle: `Driver.production` is
`Slice0EndToEnd.passes` (`Driver.production_eq`), and `Driver.run_refines` instantiates
this statement at the driver's own run on `Driver.productionProfile`. -/
abbrev Slice0SourceToLCB : Prop :=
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
      Concrete.Slice0EndToEnd.SourceLCBRefines input.project program output


/-! ## Generic pass-block contracts -/

/-- The four pass blocks' soundness from the ordered certification of their members
(`Chain.PassesCertified`), on every bundle. -/
theorem registeredMirPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .mir) : (registry passes).mirPasses.Sound :=
  Chain.RegistrySlot.sound .mirPasses certified

theorem registeredMemoryPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .memory) : (registry passes).memoryPasses.Sound :=
  Chain.RegistrySlot.sound .memoryPasses certified

theorem registeredSsaPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .ssa) : (registry passes).ssaPasses.Sound :=
  Chain.RegistrySlot.sound .ssaPasses certified

theorem registeredBirPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .bir) : (registry passes).birPasses.Sound :=
  Chain.RegistrySlot.sound .birPasses certified

/-! ## Root statements of the registered chains -/

/-- Source safety and refinement by the emitted LLVM module pair, under the exact printer premise,
for every successful run of either Slice 0 route of the production bundle on an LLVM profile, with
the exact lexer and parser runs that produce the source program: every behavior the trusted
interpretation gives the exact component and launcher bytes `concrete build` writes
(`LLVMInput.packageBytes`) is a source behavior. `Driver.run_refines_llvm` instantiates this
statement at the driver's own run. -/
abbrev Slice0SourceToLLVM : Prop :=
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
      Concrete.Slice0EndToEnd.SourceLLVMRefines input.project program output

/-- **The driver's run statement.** The run `concrete build` executes on the production bundle
at an LCB profile (`Driver.run`, the typed run with stage-tagged failures) is covered by the
source-to-LCB statement at its exact output. -/
abbrev Slice0DriverRefines : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LCBInput (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)},
    Driver.run (Driver.production
      (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) route input = .ok output →
    ∃ stream ast tree program,
      (registry (Driver.production
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).lexer.run input =
          .ok stream ∧
      Lexes input stream ∧
      (registry (Driver.production
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).parser.run stream =
          .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Concrete.Slice0EndToEnd.SourceLCBRefines input.project program output

/-- **The driver's LLVM run statement.** Under the exact printer premise of the production bundle,
the run `concrete build` executes on that bundle at an LLVM profile (`Driver.run`, the typed run
with stage-tagged failures) is covered by the source-to-LLVM statement (`Slice0SourceToLLVM`) at
its exact output. -/
abbrev Slice0DriverLLVMRefines : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)},
    P_registered_print (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) →
    Driver.run (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route input = .ok output →
    ∃ stream ast tree program,
      (registry (Driver.production
        (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))).lexer.run input =
          .ok stream ∧
      Lexes input stream ∧
      (registry (Driver.production
        (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))).parser.run stream =
          .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Concrete.Slice0EndToEnd.SourceLLVMRefines input.project program output

/-- **The bytes-to-LCB statement.** Every successful run of either Slice 0 route of the production
bundle from the bytes one `concrete build` reads (`Driver.BuildBytes`: the `SOURCE` argument, the
root manifest or its absence, the source file), at the LCB production profile whose SSA work limit
and image stack budget the resolved manifest selects, admitted the argument's bytes as a path naming a `.con` file,
resolved the manifest's bytes to the run's resolution, and has the driver's source-to-LCB
conclusion on the stage source of that path and the file's bytes: the exact lexer and parser
runs with their registered judgments, the decoded surface program, its safety and behavioral
refinement by the output. -/
abbrev Slice0BytesToLCB : Prop :=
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
        Concrete.Slice0EndToEnd.SourceLCBRefines (bytes.stageSource path).project program output

/-- **The bytes-to-LLVM statement.** Under the printer premise of the production bundle at the
LLVM production profile the resolved manifest selects, every successful run of either Slice 0 route
from the bytes one `concrete build` reads admitted the argument's bytes as a path naming a `.con`
file, resolved the manifest's bytes to the run's resolution, and has the driver's source-to-LLVM
conclusion on the stage source of that path and the file's bytes: the exact lexer and parser runs
with their registered judgments, the decoded surface program, its safety and refinement by the
exact component and launcher bytes of the output. -/
abbrev Slice0BytesToLLVM : Prop :=
  ∀ {target : Backend.LCB.Target} (route : Route) (bytes : Driver.BuildBytes)
    {resolution : Driver.Project.Resolution}
    {output : LLVMInput (Driver.productionProfile .llvm target (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings))},
    P_registered_print (Driver.production
      (Driver.productionProfile .llvm target (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings))) →
    bytes.run .llvm route target = .ok ⟨resolution, output⟩ →
    ∃ path,
      ConcreteSpec.Core.SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      Driver.conFile path = true ∧
      Driver.Project.resolve bytes.manifest = .ok resolution ∧
      ∃ stream ast tree program,
        (registry (Driver.production (Driver.productionProfile .llvm target
          (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings)))).lexer.run (bytes.stageSource path) = .ok stream ∧
        Lexes (bytes.stageSource path) stream ∧
        (registry (Driver.production (Driver.productionProfile .llvm target
          (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings)))).parser.run stream = .ok ast ∧
        ParsesWith (sliceParser slice0) stream.parserView ast ∧
        cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
        Concrete.Elab.surfaceProgram tree = some program ∧
        Concrete.Slice0EndToEnd.SourceLLVMRefines (bytes.stageSource path).project program output

/-- The LCB output-to-image step of the production bundle, on every route and native profile:
the step after `Slice0SourceToLCB` the premise catalog records, conditional on the named
LCB-path premises (proved by `Slice0EndToEnd.registered_lcb_image`). -/
abbrev Slice0LCBImage : Prop :=
  ∀ (route : Route) (profile : ImageTheorem.Profile)
    (run : NativeRun .lcb Concrete.Slice0EndToEnd.passes route profile),
    LCBOutputImage Concrete.Slice0EndToEnd.passes route profile run

/-- The LLVM native endpoint of the production bundle, on every route and native profile: the
step after `Slice0SourceToLLVM` the premise catalog records, under the same printer premise and
the named LLVM-path premises (proved by `Slice0EndToEnd.registered_llvm_image`). Every build whose
pinned handoff consumes the run's exact module pair yields an image the source program corresponds
with. -/
abbrev Slice0LLVMImage : Prop :=
  ∀ (route : Route) (profile : ImageTheorem.Profile)
    (run : NativeRun .llvm Concrete.Slice0EndToEnd.passes route profile),
    P_registered_print (Concrete.Slice0EndToEnd.passes (nativeProfile .llvm profile)) →
    ∀ {Env : Type} {platform : ImageTheorem.TargetReference Env profile.target}
      (n : ImageTheorem.NativeModels Env profile platform) (tools : ImageTheorem.NativeTools)
      (resolve : ImageTheorem.ToolResolver) (build : RegistryLLVMBuild),
      RegistryLLVMHandoffs profile tools resolve run.llvm build →
      RegistryLLVMPremises n run.llvm build →
      Chain.SourceImage n (Concrete.Slice0EndToEnd.passes (nativeProfile .llvm profile)) run.input
        build.image

end Concrete.Premises
