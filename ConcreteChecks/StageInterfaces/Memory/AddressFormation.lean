import Concrete.Interfaces.Formation

namespace StageInterfaceControls.AddressFormation

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

private def candidate (project : Project) (origin : Origin) (profile : Profile) (storage : StorageClass) :
    Memory (sliceLoweringLanguage slice0) profile :=
  let ty : EarlyTy := .scalar (.int .u8)
  let address : MemoryPlace EarlyTy ty := ⟨⟨⟨0⟩, []⟩, storage⟩
  let dest : MemoryPlace EarlyTy ty := ⟨⟨⟨1⟩, []⟩, .virtual⟩
  let inst : MemoryInst (sliceLoweringLanguage slice0) :=
    .op (opcode := .named ⟨"address"⟩) dest () .nil [] [⟨ty, address⟩]
  let block : MemoryBlock (sliceLoweringLanguage slice0) := ⟨⟨0⟩, [], [⟨origin, inst⟩], .ret none, []⟩
  { project
    entry := earlyEntry
    signatures := []
    functions := [(earlyEntry, [(⟨0⟩, ty), (⟨1⟩, ty)], ⟨⟨0⟩, #[block]⟩)]
    layouts := []
    storage := [(earlyEntry, [(⟨0⟩, storage), (⟨1⟩, .virtual)])]
    mutableLocals := []
    declarations := [] }

theorem accepts_materialized_address (project : Project) (origin : Origin) (profile : Profile) :
    (candidate project origin profile .materialized).checkAddressesMaterialized = true := rfl

theorem rejects_virtual_address (project : Project) (origin : Origin) (profile : Profile) :
    (candidate project origin profile .virtual).checkAddressesMaterialized = false := rfl

end StageInterfaceControls.AddressFormation
