import Concrete.Memory.SSARenamingCheck.Operands
import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

def InstructionChecked (memory : EarlyMem slice profile) (fn : FnId) :
    MemoryInst (EarlyLowering slice) → Prop
  | .bind dst read | .assign dst read => PlaceChecked memory fn dst ∧ ReadChecked memory fn read
  | .op dst _ args _ addresses =>
    PlaceChecked memory fn dst ∧ ArgsChecked memory fn args ∧
      (∀ address ∈ addresses, PlaceChecked memory fn address.2)
  | .addWithOverflow _ dst flag lhs rhs =>
    PlaceChecked memory fn dst ∧ PlaceChecked memory fn flag ∧
      ReadChecked memory fn lhs ∧ ReadChecked memory fn rhs
  | .beginLifetime root | .endLifetime root =>
    (∃ ty, memory.rootType fn root = some ty) ∧
      (memory.classAt fn root = some .materialized ∨ memory.classAt fn root = some .virtual)
  | .destructure src bindings =>
    PlaceChecked memory fn src ∧ (∀ binding ∈ bindings, PlaceChecked memory fn binding.2.2)
  | .call callee dst reads _ =>
    (∀ dest ∈ dst, PlaceChecked memory fn dest.2) ∧ CallResultChecked memory callee dst ∧
      (∀ read ∈ reads, ReadChecked memory fn read.2)

private def readRegister (binding : TypedRead slice) : Option Nat :=
  match binding.2 with
  | .literal _ => none
  | .value reg => some reg.id

private def registerIds (env : CheckEnv slice) : List Nat :=
  env.bindings.filterMap (fun entry => readRegister entry.2)

private theorem lookup_registerIds {env : CheckEnv slice} {root ty} {reg : SSAValue EarlyTy ty}
    (bound : env.rho root = some ⟨ty, .value reg⟩) : reg.id ∈ registerIds env :=
  List.mem_filterMap.mpr ⟨(root, ⟨ty, .value reg⟩), AList.lookup_mem bound, rfl⟩

def checkFresh (site : Occurrence) (env : CheckEnv slice) (defined : List Nat) (ops : Body slice) :
    CheckM { ids : List Nat // ids = ops.flatMap (fun op => (opDefs op).map fun dst => dst.2.id) ++ defined ∧
      Env.AvoidsDefs env.rho ops } := do
  let new := ops.flatMap fun op => (opDefs op).map fun dst => dst.2.id
  let used := registerIds env
  let _ ← require ⟨``Env.AvoidsDefs, 1⟩ site new.Nodup
  let fresh ← requireAll (p := fun id => id ∉ used ∧ id ∉ defined) ⟨``Env.AvoidsDefs, 1⟩ site new
  return ⟨new ++ defined, rfl, by
    intro root ty reg bound op member dst definedHere eq
    have occurrence : dst.2.id ∈ new :=
      List.mem_flatMap.mpr ⟨op, member, List.mem_map_of_mem (f := fun d => d.2.id) definedHere⟩
    exact (fresh.down _ occurrence).1 (eq ▸ lookup_registerIds bound)⟩

structure OrdinaryCheck (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (env : CheckEnv slice) (inst : LocatedOp (MemoryInst (EarlyLowering slice)))
    (body : Body slice) (origins : List Origin) where
  after : CheckEnv slice
  ops : Body slice
  remaining : Body slice
  dropped : List Origin
  remainingOrigins : List Origin
  consumed : body = ops ++ remaining
  consumedOrigins : origins = dropped ++ remainingOrigins
  static : InstructionChecked memory site.fn inst.instruction
  renamed : InstRenames (language := sliceLanguage slice) memory site.fn site.block idx
    env.rho inst ops dropped after.rho

private def popOrigin (site : Occurrence) (origin : Origin) (origins : List Origin) :
    CheckM { tail : List Origin // origins = origin :: tail } := do
  tick site
  match alignment : origins with
  | actual :: tail =>
    let equal ← require ⟨``InstRenames, 1⟩ site (actual = origin)
    return ⟨tail, alignment.trans (congrArg (· :: tail) equal.down)⟩
  | [] => reject ⟨``InstRenames, 1⟩ site

private def checkLifetimeInst (site : Occurrence) (root : PlaceId) (beginning : Bool)
    (instruction : SSAInst (EarlyLowering slice)) :
    CheckM (PLift (instruction = if beginning then .beginLifetime root else .endLifetime root)) :=
  match beginning, instruction with
  | true, .beginLifetime place => do
    let same ← require ⟨``InstRenames, 1⟩ site (place = root)
    return ⟨congrArg SSAInst.beginLifetime same.down⟩
  | false, .endLifetime place => do
    let same ← require ⟨``InstRenames, 1⟩ site (place = root)
    return ⟨congrArg SSAInst.endLifetime same.down⟩
  | _, _ => reject ⟨``InstRenames, 1⟩ site

private def checkLifetime (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (origin : Origin) (root : PlaceId) (beginning : Bool) (env : CheckEnv slice)
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env
      ⟨origin, if beginning then .beginLifetime root else .endLifetime root⟩ body origins) := do
  tick site
  let declared ← match h : memory.rootType site.fn root with
    | none => reject ⟨``Memory.rootType, 1⟩ site
    | some ty => pure (⟨⟨ty, h⟩⟩ : PLift (∃ ty, memory.rootType site.fn root = some ty))
  let after := if beginning then env else env.erase root
  tick site
  match storage : memory.classAt site.fn root with
  | none => reject ⟨``Memory.classAt, 1⟩ site
  | some .virtual =>
    let tail ← popOrigin site origin origins
    return ⟨after, [], body, [origin], tail.val, rfl, tail.property, by
      cases beginning <;> exact ⟨declared.down, .inr storage⟩, by
      cases beginning
      · change InstRenames (language := sliceLanguage slice) memory site.fn site.block idx env.rho
          ⟨origin, .endLifetime root⟩ [] [origin] (env.erase root).rho
        rw [CheckEnv.rho_erase]
        exact .endVirtual storage
      · exact .beginVirtual storage⟩
  | some .materialized =>
    tick site
    match fetched : body with
    | .located actual instruction :: tail =>
      let sameOrigin ← require ⟨``InstRenames, 1⟩ site (actual = origin)
      let sameInst ← checkLifetimeInst site root beginning instruction
      return ⟨after, [.located origin (if beginning then .beginLifetime root else .endLifetime root)],
        tail, [], origins, by rw [fetched, sameOrigin.down, sameInst.down]; rfl, rfl, by
          cases beginning <;> exact ⟨declared.down, .inl storage⟩, by
          cases beginning
          · change InstRenames (language := sliceLanguage slice) memory site.fn site.block idx env.rho
              ⟨origin, .endLifetime root⟩ [.located origin (.endLifetime root)] [] (env.erase root).rho
            rw [CheckEnv.rho_erase]
            exact .endMaterialized storage
          · exact .beginMaterialized storage⟩
    | _ => reject ⟨``InstRenames, 1⟩ site

def checkAssign (site : Occurrence) (origin : Origin) {ty : EarlyTy}
    (dst : Place EarlyTy ty) (value : SSARead EarlyTy (EarlyLowering slice).literal ty)
    (body : Body slice) :
    CheckM { tail : Body slice // body = .located origin (.assign dst value) :: tail } := do
  tick site
  match fetched : body with
  | .located actual (.assign (ty := actualTy) actualDst actualValue) :: tail =>
    if h : actualTy = ty then
      let sameOrigin ← require ⟨``TransferDestRenames, 1⟩ site (actual = origin)
      let sameDest ← require ⟨``TransferDestRenames, 1⟩ site ((h ▸ actualDst) = dst)
      let sameValue ← require ⟨``TransferDestRenames, 1⟩ site ((h ▸ actualValue) = value)
      return ⟨tail, by
        subst actualTy
        have ho := sameOrigin.down
        have hd : actualDst = dst := sameDest.down
        have hv : actualValue = value := sameValue.down
        rw [fetched, ho, hd, hv]⟩
    else reject ⟨``TransferDestRenames, 1⟩ site
  | _ => reject ⟨``TransferDestRenames, 1⟩ site

private def checkTransfer (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (origin : Origin) (bind : Bool) (env : CheckEnv slice) {ty : EarlyTy}
    (dst : MemoryPlace EarlyTy ty) (read : MemoryRead EarlyTy (EarlyLowering slice).literal ty)
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env
      ⟨origin, if bind then .bind dst read else .assign dst read⟩ body origins) := do
  let input ← checkRead memory site (.instOperand site.fn site.block idx 0) env read body
  let checked ← checkPlace memory site dst
  match h : dst.storage with
  | .materialized =>
    let tail ← checkAssign site origin dst.logical input.value input.remaining
    return ⟨input.envAfter, input.loads ++ [.located origin (.assign dst.logical input.value)],
      tail.val, [], origins, by rw [List.append_assoc]; exact input.consumed.trans (congrArg (input.loads ++ ·) tail.property), rfl,
      by cases bind <;> exact ⟨checked.down, input.static⟩, by
        obtain ⟨logical, storage⟩ := dst
        cases h
        cases bind
        · exact .assign input.renamed .materialized
        · exact .bind input.renamed .materialized⟩
  | .virtual =>
    let tail ← popOrigin site origin origins
    return ⟨input.envAfter.insert dst.logical.root ⟨ty, input.value⟩, input.loads ++ [],
      input.remaining, [origin], tail.val, by rw [List.append_nil, ← input.consumed], tail.property,
      by cases bind <;> exact ⟨checked.down, input.static⟩, by
        have empty := checked.down.choose_spec.2.2.2 h
        obtain ⟨logical, storage⟩ := dst
        cases h
        obtain ⟨root, path⟩ := logical
        change path = [] at empty
        cases empty
        rw [CheckEnv.rho_insert]
        cases bind
        · exact .assign input.renamed .virtual
        · exact .bind input.renamed .virtual⟩

private structure CheckedCallDest (memory : EarlyMem slice profile) (site : Occurrence)
    (callee : FnId) (before : CheckEnv slice)
    (dst : Option (Sigma (MemoryPlace EarlyTy))) (dest : Option (Sigma (SSADest EarlyTy))) where
  after : CheckEnv slice
  place : ∀ d ∈ dst, PlaceChecked memory site.fn d.2
  resultType : CallResultChecked memory callee dst
  renamed : CallDestRenames (language := sliceLanguage slice) (lang := EarlyLowering slice)
    before.rho dst dest after.rho

private def checkCallDest (memory : EarlyMem slice profile) (site : Occurrence) (callee : FnId)
    (before : CheckEnv slice) (dst : Option (Sigma (MemoryPlace EarlyTy)))
    (dest : Option (Sigma (SSADest EarlyTy))) :
    CheckM (CheckedCallDest memory site callee before dst dest) :=
  match dst, dest with
  | none, none => pure ⟨before, (fun _ h => nomatch h), trivial, .none⟩
  | some ⟨ty, target⟩, some ⟨actualTy, result⟩ => do
    tick site
    match found : AList.lookup memory.signatures callee with
    | none => reject ⟨``CallResultChecked, 1⟩ site
    | some signature =>
      let same ← require ⟨``CallResultChecked, 1⟩ site (signature.result = some ty)
      if eq : actualTy = ty then
        let checked ← checkDest memory site before target (eq ▸ result)
        return ⟨checked.envAfter, (fun _ h => Option.some.inj h ▸ checked.static),
          ⟨signature, found, same.down⟩, by subst actualTy; exact .some checked.renamed⟩
      else reject ⟨``CallDestRenames, 1⟩ site
  | _, _ => reject ⟨``CallDestRenames, 1⟩ site

private def checkCall (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (origin : Origin) (callee : FnId) (dst : Option (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (checks : List OperationCheck) (env : CheckEnv slice) (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .call callee dst args checks⟩ body origins) := do
  let operands ← checkOperands memory site (.instOperand site.fn site.block idx) args 0 env body
  tick site
  match consumed : operands.remaining with
  | .located actualOrigin (.call actualCallee dest actualArgs actualChecks) :: tail =>
    let sameOrigin ← require ⟨``InstRenames.call, 1⟩ site (actualOrigin = origin)
    let sameCallee ← require ⟨``InstRenames.call, 1⟩ site (actualCallee = callee)
    let sameArgs ← require ⟨``InstRenames.call, 1⟩ site (actualArgs = operands.values)
    let sameChecks ← require ⟨``InstRenames.call, 1⟩ site (actualChecks = checks)
    let renamed ← checkCallDest memory site callee operands.envAfter dst dest
    return ⟨renamed.after, operands.loads ++ [.located origin (.call callee dest operands.values checks)],
      tail, [], origins, by
        rw [List.append_assoc]
        apply operands.consumed.trans (congrArg (operands.loads ++ ·) _)
        rw [consumed, sameOrigin.down, sameCallee.down, sameArgs.down, sameChecks.down]
        rfl, rfl, ⟨renamed.place, renamed.resultType, operands.static⟩,
      .call operands.renamed renamed.renamed⟩
  | _ => reject ⟨``InstRenames.call, 1⟩ site

private theorem typedArgs_injective {types : List EarlyTy}
    {left right : Args (SSARead EarlyTy (EarlyLowering slice).literal) types}
    (equal : typedArgs left = typedArgs right) : left = right := by
  induction left with
  | nil => cases right; rfl
  | cons head tail ih =>
    cases right with
    | cons other rest =>
      have aligned := List.cons.inj equal
      cases (Sigma.mk.inj aligned.1).2
      cases ih aligned.2
      rfl

def checkPlaces (memory : EarlyMem slice profile) (site : Occurrence) :
    (places : List (Sigma (MemoryPlace EarlyTy))) →
      CheckM (PLift (∀ p ∈ places, PlaceChecked memory site.fn p.2))
  | [] => pure ⟨fun _ h => nomatch h⟩
  | p :: rest => do
    let head ← checkPlace memory site p.2
    let tail ← checkPlaces memory site rest
    return ⟨fun q member => by
      rcases List.mem_cons.mp member with rfl | h
      · exact head.down
      · exact tail.down q h⟩

private def checkOperation (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) {opcode : Operator} {types : List EarlyTy} {ty : EarlyTy}
    (dst : MemoryPlace EarlyTy ty) (op : (EarlyLowering slice).operation opcode types ty)
    (args : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types)
    (checks : List OperationCheck) (addresses : List (Sigma (MemoryPlace EarlyTy)))
    (ordinary : ¬ (MemoryInst.op dst op args checks addresses).HasResidualAdd)
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .op dst op args checks addresses⟩ body origins) := do
  let inputs ← checkArgs memory site (.instOperand site.fn site.block idx) args 0 env body
  let addressFacts ← checkPlaces memory site addresses
  tick site
  match consumed : inputs.remaining with
  | .located actualOrigin (.op (opcode := actualOpcode) (types := actualTypes) (ty := actualTy)
      dest actualOp actualArgs actualChecks actualAddresses) :: tail =>
    if sameOpcode : actualOpcode = opcode then
      if sameTypes : actualTypes = types then
        if sameTy : actualTy = ty then
          let sameOrigin ← require ⟨``InstRenames.operation, 1⟩ site (actualOrigin = origin)
          let sameArgs ← require ⟨``InstRenames.operation, 1⟩ site
            (typedArgs (sameTypes ▸ actualArgs) = typedArgs inputs.values)
          let sameChecks ← require ⟨``InstRenames.operation, 1⟩ site (actualChecks = checks)
          let sameAddresses ← require ⟨``InstRenames.operation, 1⟩ site
            (actualAddresses = addresses.map fun p => ⟨p.1, p.2.logical⟩)
          let checked ← checkDest memory site inputs.envAfter dst (sameTy ▸ dest)
          return ⟨checked.envAfter,
            inputs.loads ++ [.located origin (.op (sameTy ▸ dest) op inputs.values checks
              (addresses.map fun p => ⟨p.1, p.2.logical⟩))], tail, [], origins, by
              subst actualOpcode actualTypes actualTy
              have opEq : actualOp = op := @Subsingleton.elim Unit inferInstance _ _
              have vals : actualArgs = inputs.values := typedArgs_injective sameArgs.down
              rw [List.append_assoc]
              apply inputs.consumed.trans (congrArg (inputs.loads ++ ·) _)
              rw [consumed, sameOrigin.down, opEq, vals, sameChecks.down, sameAddresses.down]
              rfl, rfl, ⟨checked.static, inputs.static, addressFacts.down⟩,
            .operation ordinary inputs.renamed checked.renamed⟩
        else reject ⟨``InstRenames.operation, 1⟩ site
      else reject ⟨``InstRenames.operation, 1⟩ site
    else reject ⟨``InstRenames.operation, 1⟩ site
  | _ => reject ⟨``InstRenames.operation, 1⟩ site

instance {a b : EarlyTy} (left : SSADest EarlyTy a) (right : SSADest EarlyTy b) :
    Decidable (left.Disjoint right) :=
  match left, right with
  | .reg l, .reg r => inferInstanceAs (Decidable (l.id ≠ r.id))
  | .place l, .place r => inferInstanceAs (Decidable (placesDisjoint l r))
  | .reg _, .place _ | .place _, .reg _ => isTrue trivial

structure CheckedAdd (slice : Slice) (origin : Origin) (t : IntTy)
    (lhs rhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (body : Body slice) where
  sum : SSADest EarlyTy ((EarlyLowering slice).intTy t)
  flag : SSADest EarlyTy (EarlyLowering slice).bool
  tail : Body slice
  consumed : body = .located origin (.addWithOverflow t sum flag lhs rhs) :: tail
  disjoint : sum.Disjoint flag

def checkAdd (site : Occurrence) (origin : Origin) (t : IntTy)
    (lhs rhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (body : Body slice) : CheckM (CheckedAdd slice origin t lhs rhs body) := do
  tick site
  match consumed : body with
  | .located actualOrigin (.addWithOverflow actualT sum flag actualLhs actualRhs) :: tail =>
    if ht : actualT = t then
      let sum' := ht ▸ sum
      let ho ← require ⟨``InstRenames.addWithOverflow, 1⟩ site (actualOrigin = origin)
      let hl ← require ⟨``InstRenames.addWithOverflow, 1⟩ site ((ht ▸ actualLhs) = lhs)
      let hr ← require ⟨``InstRenames.addWithOverflow, 1⟩ site ((ht ▸ actualRhs) = rhs)
      let hd ← require ⟨``SSADest.Disjoint, 1⟩ site (sum'.Disjoint flag)
      return ⟨sum', flag, tail, by
        subst actualT
        have l : actualLhs = lhs := hl.down
        have r : actualRhs = rhs := hr.down
        rw [consumed, ho.down, l, r], hd.down⟩
    else reject ⟨``InstRenames.addWithOverflow, 1⟩ site
  | _ => reject ⟨``InstRenames.addWithOverflow, 1⟩ site

private def checkCheckedAdd (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) (t : IntTy)
    (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (flag : MemoryPlace EarlyTy (EarlyLowering slice).bool)
    (lhs rhs : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ body origins) := do
  let left ← checkRead memory site (.instOperand site.fn site.block idx 0) env lhs body
  let right ← checkRead memory site (.instOperand site.fn site.block idx 1) left.envAfter rhs left.remaining
  let add ← checkAdd site origin t left.value right.value right.remaining
  let sum ← checkDest memory site right.envAfter dst add.sum
  let overflow ← checkDest memory site sum.envAfter flag add.flag
  return ⟨overflow.envAfter, left.loads ++ right.loads ++
    [.located origin (.addWithOverflow t add.sum add.flag left.value right.value)],
    add.tail, [], origins, by
      simp only [List.append_assoc]
      exact left.consumed.trans (congrArg (left.loads ++ ·)
        (right.consumed.trans (congrArg (right.loads ++ ·) add.consumed))),
    rfl, ⟨sum.static, overflow.static, left.static, right.static⟩,
    .addWithOverflow left.renamed right.renamed sum.renamed overflow.renamed add.disjoint⟩

private structure CheckedAggregate (memory : EarlyMem slice profile) (site : Occurrence)
    (env : CheckEnv slice) {ty : EarlyTy} (src : MemoryPlace EarlyTy ty) (aggregate : SSAAggregate EarlyTy ty) where
  after : CheckEnv slice
  static : PlaceChecked memory site.fn src
  renamed : AggregateRenames (language := sliceLanguage slice) (lang := EarlyLowering slice)
    env.rho src aggregate after.rho

private def checkAggregate (memory : EarlyMem slice profile) (site : Occurrence)
    (env : CheckEnv slice) {ty : EarlyTy} (src : MemoryPlace EarlyTy ty) (aggregate : SSAAggregate EarlyTy ty) :
    CheckM (CheckedAggregate memory site env src aggregate) :=
  match src, aggregate with
  | ⟨p, .materialized⟩, .materialized q => do
    let checked ← checkPlace memory site ⟨p, .materialized⟩
    let same ← require ⟨``AggregateRenames, 1⟩ site (p = q)
    return ⟨env, checked.down, by rw [← same.down]; exact .materialized⟩
  | ⟨⟨root, path⟩, .virtual⟩, .register reg => do
    let checked ← checkPlace memory site (⟨⟨root, path⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
    let bound ← require ⟨``AggregateRenames, 1⟩ site (env.lookup root = some ⟨ty, .value reg⟩)
    let after := if (sliceLanguage slice).operands.isCopy ty then env else env.erase root
    return ⟨after, checked.down, by
      have empty := checked.down.choose_spec.2.2.2 rfl
      change path = [] at empty
      cases empty
      have eq : after.rho =
          if (sliceLanguage slice).operands.isCopy ty then env.rho else updateRho env.rho root none := by
        unfold after
        split
        · rfl
        · exact CheckEnv.rho_erase env root
      rw [eq]
      exact .virtual bound.down⟩
  | _, _ => reject ⟨``AggregateRenames, 1⟩ site

private structure CheckedBindings (memory : EarlyMem slice profile) (site : Occurrence)
    (env : CheckEnv slice)
    (fields : List (FieldId × Sigma (MemoryPlace EarlyTy))) (dests : List (FieldId × Sigma (SSADest EarlyTy))) where
  after : CheckEnv slice
  static : ∀ field ∈ fields, PlaceChecked memory site.fn field.2.2
  renamed : BindingsRename (language := sliceLanguage slice) (lang := EarlyLowering slice)
    env.rho fields dests after.rho

private def checkBindings (memory : EarlyMem slice profile) (site : Occurrence) (env : CheckEnv slice)
    (fields : List (FieldId × Sigma (MemoryPlace EarlyTy))) (dests : List (FieldId × Sigma (SSADest EarlyTy))) :
    CheckM (CheckedBindings memory site env fields dests) :=
  match fields, dests with
  | [], [] => pure ⟨env, (fun _ h => nomatch h), .nil⟩
  | (field, ⟨ty, place⟩) :: rest, (actual, ⟨actualTy, dest⟩) :: tail => do
    tick site
    if hf : actual = field then
      if ht : actualTy = ty then
        let checked ← checkDest memory site env place (ht ▸ dest)
        let next ← checkBindings memory site checked.envAfter rest tail
        return ⟨next.after, by
          intro f h
          rcases List.mem_cons.mp h with rfl | member
          · exact checked.static
          · exact next.static f member, by
          subst actual actualTy
          exact .cons checked.renamed next.renamed⟩
      else reject ⟨``BindingsRename, 1⟩ site
    else reject ⟨``BindingsRename, 1⟩ site
  | _, _ => reject ⟨``BindingsRename, 1⟩ site

private def checkDestructure (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) {ty : EarlyTy} (src : MemoryPlace EarlyTy ty)
    (fields : List (FieldId × Sigma (MemoryPlace EarlyTy))) (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .destructure src fields⟩ body origins) := do
  tick site
  match consumed : body with
  | .located actualOrigin (.destructure (ty := actualTy) aggregate dests) :: tail =>
    if ht : actualTy = ty then
      let originEq ← require ⟨``InstRenames.destructure, 1⟩ site (actualOrigin = origin)
      let checked ← checkAggregate memory site env src (ht ▸ aggregate)
      let fields ← checkBindings memory site checked.after fields dests
      return ⟨fields.after, [.located origin (.destructure (ht ▸ aggregate) dests)], tail, [], origins,
        by subst actualTy; rw [consumed, originEq.down]; rfl, rfl,
        ⟨checked.static, fields.static⟩, .destructure checked.renamed fields.renamed⟩
    else reject ⟨``InstRenames.destructure, 1⟩ site
  | _ => reject ⟨``InstRenames.destructure, 1⟩ site

def checkOrdinary (memory : EarlyMem slice profile) (site : Occurrence) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) (inst : MemoryInst (EarlyLowering slice))
    (ordinary : ¬ inst.HasResidualAdd) (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, inst⟩ body origins) :=
  match inst, ordinary with
  | .bind dst read, _ => checkTransfer memory site idx origin true env dst read body origins
  | .assign dst read, _ => checkTransfer memory site idx origin false env dst read body origins
  | .beginLifetime root, _ => checkLifetime memory site idx origin root true env body origins
  | .endLifetime root, _ => checkLifetime memory site idx origin root false env body origins
  | .op dst op args checks addresses, ordinary =>
    checkOperation memory site idx env origin dst op args checks addresses ordinary body origins
  | .addWithOverflow t dst flag lhs rhs, _ =>
    checkCheckedAdd memory site idx env origin t dst flag lhs rhs body origins
  | .call callee dst args checks, _ => checkCall memory site idx origin callee dst args checks env body origins
  | .destructure src fields, _ => checkDestructure memory site idx env origin src fields body origins

end Concrete.Memory.SSARenamingCheck
