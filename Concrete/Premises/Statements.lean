import Concrete.Theorem
import Concrete.Slice0EndToEnd
import Concrete.Chain.Native
import Concrete.Driver.Registry

/-!
# The registered claim statements

The fixed propositions the registered chains are bound to (`Concrete.Driver.Slice0Registration`):
the public source-to-LCB statement, the driver and LLVM run statements, and the production
bundle's LCB output-to-image step. The native continuation's statements, over one run of a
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

/-- **Registered LLVM run statement.** Under the exact printer premise, every successful run of
either Slice 0 route of the production bundle on an LLVM profile is realized slot by slot over
the route's slot sequence, each stage's run and accepted contract retained up to the exact LLVM
output. -/
abbrev RegistryLLVMRealizes : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)},
    P_registered_print (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) →
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route).run input =
        .ok output →
    (Chain.routeSlots route).Realizes (registry (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))) input output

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
with stage-tagged failures) is realized slot by slot over the route's slot sequence up to its
exact LLVM output, as `RegistryLLVMRealizes` states for the registered run. -/
abbrev Slice0DriverLLVMRealizes : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)},
    P_registered_print (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) →
    Driver.run (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route input = .ok output →
    (Chain.routeSlots route).Realizes (registry (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))) input output

/-- The LCB output-to-image step of the production bundle, on every route and native profile:
the step after `Slice0SourceToLCB` the premise catalog records, conditional on the named
LCB-path premises (proved by `Slice0EndToEnd.registered_lcb_image`). -/
abbrev Slice0LCBImage : Prop :=
  ∀ (route : Route) (profile : ImageTheorem.Profile)
    (run : NativeRun .lcb Concrete.Slice0EndToEnd.passes route profile),
    LCBOutputImage Concrete.Slice0EndToEnd.passes route profile run

end Concrete.Premises
