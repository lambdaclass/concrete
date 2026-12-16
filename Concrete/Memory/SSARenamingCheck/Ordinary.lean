import Concrete.Memory.SSARenamingCheck.Operands

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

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
  let rule : CheckRule := ⟨``Env.AvoidsDefs, 1, by decide⟩
  let new ← meteredFlatMap site (fun op => (opDefs op).map fun dst => dst.2.id)
    (fun op => do
      let defs ← meteredOpDefs site op
      let ids ← mapRows site (fun dst => dst.2.id) defs.val
      return ⟨ids.val, by rw [ids.property, defs.property]⟩) ops
  let used ← meteredFilterMap site (fun entry => readRegister entry.2) env.bindings
  let _ ← checkDistinctIndexed rule site new.val
  let fresh ← requireEach site (fun id => do
    let notUsed ← requireAbsent rule site id used.val
    let notDefined ← requireAbsent rule site id defined
    pure (⟨⟨notUsed.down, notDefined.down⟩⟩ : PLift (id ∉ used.val ∧ id ∉ defined))) new.val
  let combined ← meteredAppend site defined new.val
  return ⟨combined.val, combined.property.trans (congrArg (· ++ defined) new.property), by
    intro root ty reg bound op member dst definedHere eq
    have occurrence : dst.2.id ∈ new.val := by
      rw [new.property]
      exact List.mem_flatMap.mpr ⟨op, member, List.mem_map_of_mem (f := fun d => d.2.id) definedHere⟩
    apply (fresh.down _ occurrence).1
    rw [used.property]
    exact eq ▸ lookup_registerIds bound⟩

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
    let equal ← requireEq ⟨``InstRenames, 1, by decide⟩ site actual origin
    return ⟨tail, alignment.trans (congrArg (· :: tail) equal.down)⟩
  | [] => reject ⟨``InstRenames, 1, by decide⟩ site

private def checkLifetimeInst (site : Occurrence) (root : PlaceId) (beginning : Bool)
    (instruction : SSAInst (EarlyLowering slice)) :
    CheckM (PLift (instruction = if beginning then .beginLifetime root else .endLifetime root)) :=
  match beginning, instruction with
  | true, .beginLifetime place => do
    let same ← requireEq ⟨``InstRenames, 1, by decide⟩ site place root
    return ⟨congrArg SSAInst.beginLifetime same.down⟩
  | false, .endLifetime place => do
    let same ← requireEq ⟨``InstRenames, 1, by decide⟩ site place root
    return ⟨congrArg SSAInst.endLifetime same.down⟩
  | _, _ => reject ⟨``InstRenames, 1, by decide⟩ site

private def checkLifetime (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (origin : Origin) (root : PlaceId) (beginning : Bool) (env : CheckEnv slice)
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env
      ⟨origin, if beginning then .beginLifetime root else .endLifetime root⟩ body origins) := do
  tick site
  let rootTy ← rootTypeMetered memory site tables root
  let declared ← match h : rootTy.val with
    | none => reject ⟨``Memory.rootType, 1, by decide⟩ site
    | some ty => pure (⟨⟨ty, rootTy.property.symm.trans h⟩⟩ : PLift (∃ ty, memory.rootType site.fn root = some ty))
  let after ← env.eraseWhenMetered site root (!beginning)
  tick site
  let classification ← classAtMetered memory site tables root
  match found : classification.val with
  | none => reject ⟨``Memory.classAt, 1, by decide⟩ site
  | some .virtual =>
    have storage := classification.property.symm.trans found
    let tail ← popOrigin site origin origins
    return ⟨after.val, [], body, [origin], tail.val, rfl, tail.property, by
      cases beginning <;> exact ⟨declared.down, .inr storage⟩, by
      rw [after.property]
      cases beginning
      · change InstRenames (language := sliceLanguage slice) memory site.fn site.block idx env.rho
          ⟨origin, .endLifetime root⟩ [] [origin] (env.erase root).rho
        rw [CheckEnv.rho_erase]
        exact .endVirtual storage
      · exact .beginVirtual storage⟩
  | some .materialized =>
    have storage := classification.property.symm.trans found
    tick site
    match fetched : body with
    | .located actual instruction :: tail =>
      let sameOrigin ← requireEq ⟨``InstRenames, 1, by decide⟩ site actual origin
      let sameInst ← checkLifetimeInst site root beginning instruction
      return ⟨after.val, [.located origin (if beginning then .beginLifetime root else .endLifetime root)],
        tail, [], origins, by rw [fetched, sameOrigin.down, sameInst.down]; rfl, rfl, by
          cases beginning <;> exact ⟨declared.down, .inl storage⟩, by
          rw [after.property]
          cases beginning
          · change InstRenames (language := sliceLanguage slice) memory site.fn site.block idx env.rho
              ⟨origin, .endLifetime root⟩ [.located origin (.endLifetime root)] [] (env.erase root).rho
            rw [CheckEnv.rho_erase]
            exact .endMaterialized storage
          · exact .beginMaterialized storage⟩
    | _ => reject ⟨``InstRenames, 1, by decide⟩ site

def checkAssign (site : Occurrence) (origin : Origin) {ty : EarlyTy}
    (dst : Place EarlyTy ty) (value : SSARead EarlyTy (EarlyLowering slice).literal ty)
    (body : Body slice) :
    CheckM { tail : Body slice // body = .located origin (.assign dst value) :: tail } := do
  tick site
  match fetched : body with
  | .located actual (.assign (ty := actualTy) actualDst actualValue) :: tail =>
    let h ← requireEq ⟨``TransferDestRenames, 1, by decide⟩ site actualTy ty
    have h := h.down
    let sameOrigin ← requireEq ⟨``TransferDestRenames, 1, by decide⟩ site actual origin
    let sameDest ← requireEq ⟨``TransferDestRenames, 1, by decide⟩ site (h ▸ actualDst) dst
    let sameValue ← requireEq ⟨``TransferDestRenames, 1, by decide⟩ site (h ▸ actualValue) value
    return ⟨tail, by
      subst actualTy
      have ho := sameOrigin.down
      have hd : actualDst = dst := sameDest.down
      have hv : actualValue = value := sameValue.down
      rw [fetched, ho, hd, hv]⟩
  | _ => reject ⟨``TransferDestRenames, 1, by decide⟩ site

private def checkTransfer (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (origin : Origin) (bind : Bool) (env : CheckEnv slice) {ty : EarlyTy}
    (dst : MemoryPlace EarlyTy ty) (read : MemoryRead EarlyTy (EarlyLowering slice).literal ty)
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env
      ⟨origin, if bind then .bind dst read else .assign dst read⟩ body origins) := do
  let input ← checkRead memory site tables (.instOperand site.fn site.block idx 0) env read body
  let checked ← checkPlace memory site tables dst
  match h : dst.storage with
  | .materialized =>
    let tail ← checkAssign site origin dst.logical input.value input.remaining
    let ops ← meteredAppend site [.located origin (.assign dst.logical input.value)] input.loads
    return ⟨input.envAfter, ops.val,
      tail.val, [], origins, by rw [ops.property, List.append_assoc]; exact input.consumed.trans (congrArg (input.loads ++ ·) tail.property), rfl,
      by cases bind <;> exact ⟨checked.down, input.static⟩, by
        rw [ops.property]
        obtain ⟨logical, storage⟩ := dst
        cases h
        cases bind
        · exact .assign input.renamed .materialized
        · exact .bind input.renamed .materialized⟩
  | .virtual =>
    let tail ← popOrigin site origin origins
    let after ← input.envAfter.insertMetered site dst.logical.root ⟨ty, input.value⟩
    return ⟨after.val, input.loads,
      input.remaining, [origin], tail.val, by rw [← input.consumed], tail.property,
      by cases bind <;> exact ⟨checked.down, input.static⟩, by
        have empty := checked.down.choose_spec.2.2.2 h
        obtain ⟨logical, storage⟩ := dst
        cases h
        obtain ⟨root, path⟩ := logical
        change path = [] at empty
        cases empty
        rw [after.property, CheckEnv.rho_insert]
        rw [← List.append_nil input.loads]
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

private def checkCallDest (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (callee : FnId)
    (before : CheckEnv slice) (dst : Option (Sigma (MemoryPlace EarlyTy)))
    (dest : Option (Sigma (SSADest EarlyTy))) :
    CheckM (CheckedCallDest memory site callee before dst dest) :=
  match dst, dest with
  | none, none => pure ⟨before, (fun _ h => nomatch h), trivial, .none⟩
  | some ⟨ty, target⟩, some ⟨actualTy, result⟩ => do
    tick site
    let signatureAt ← meteredLookup site callee memory.signatures
    match found : signatureAt.val with
    | none => reject ⟨``CallResultChecked, 1, by decide⟩ site
    | some signature =>
      let same ← requireEq ⟨``CallResultChecked, 1, by decide⟩ site signature.result (some ty)
      let eq ← requireEq ⟨``CallDestRenames, 1, by decide⟩ site actualTy ty
      have eq := eq.down
      let checked ← checkDest memory site tables before target (eq ▸ result)
      return ⟨checked.envAfter, (fun _ h => Option.some.inj h ▸ checked.static),
        ⟨signature, signatureAt.property.symm.trans found, same.down⟩, by subst actualTy; exact .some checked.renamed⟩
  | _, _ => reject ⟨``CallDestRenames, 1, by decide⟩ site

private def checkCall (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (origin : Origin) (callee : FnId) (dst : Option (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (checks : List OperationCheck) (env : CheckEnv slice) (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .call callee dst args checks⟩ body origins) := do
  let operands ← checkOperands memory site tables (.instOperand site.fn site.block idx) args 0 env body
  tick site
  match consumed : operands.remaining with
  | .located actualOrigin (.call actualCallee dest actualArgs actualChecks) :: tail =>
    let sameOrigin ← requireEq ⟨``InstRenames.call, 1, by decide⟩ site actualOrigin origin
    let sameCallee ← requireEq ⟨``InstRenames.call, 1, by decide⟩ site actualCallee callee
    let sameArgs ← requireEq ⟨``InstRenames.call, 1, by decide⟩ site actualArgs operands.values
    let sameChecks ← requireEq ⟨``InstRenames.call, 1, by decide⟩ site actualChecks checks
    let renamed ← checkCallDest memory site tables callee operands.envAfter dst dest
    let ops ← meteredAppend site [.located origin (.call callee dest operands.values checks)] operands.loads
    return ⟨renamed.after, ops.val, tail, [], origins, by
        rw [ops.property, List.append_assoc]
        apply operands.consumed.trans (congrArg (operands.loads ++ ·) _)
        rw [consumed, sameOrigin.down, sameCallee.down, sameArgs.down, sameChecks.down]
        rfl, rfl, ⟨renamed.place, renamed.resultType, operands.static⟩,
      ops.property.symm ▸ .call operands.renamed renamed.renamed⟩
  | _ => reject ⟨``InstRenames.call, 1, by decide⟩ site

private theorem argsRows_eq_typedArgs {Ty : Type} {F : Ty → Type} {types : List Ty}
    (args : Args F types) : argsRows args = typedArgs args := by
  induction args <;> simp_all [argsRows, typedArgs]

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

def checkPlaces (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) :
    (places : List (Sigma (MemoryPlace EarlyTy))) →
      CheckM (PLift (∀ p ∈ places, PlaceChecked memory site.fn p.2))
  | [] => pure ⟨fun _ h => nomatch h⟩
  | p :: rest => do
    let head ← checkPlace memory site tables p.2
    let tail ← checkPlaces memory site tables rest
    return ⟨fun q member => by
      rcases List.mem_cons.mp member with rfl | h
      · exact head.down
      · exact tail.down q h⟩

private def checkOperation (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) {opcode : Operator} {types : List EarlyTy} {ty : EarlyTy}
    (dst : MemoryPlace EarlyTy ty) (op : (EarlyLowering slice).operation opcode types ty)
    (args : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types)
    (checks : List OperationCheck) (addresses : List (Sigma (MemoryPlace EarlyTy)))
    (ordinary : ¬ (MemoryInst.op dst op args checks addresses).HasResidualAdd)
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .op dst op args checks addresses⟩ body origins) := do
  let inputs ← checkArgs memory site tables (.instOperand site.fn site.block idx) args 0 env body
  let addressFacts ← checkPlaces memory site tables addresses
  tick site
  match consumed : inputs.remaining with
  | .located actualOrigin (.op (opcode := actualOpcode) (types := actualTypes) (ty := actualTy)
      dest actualOp actualArgs actualChecks actualAddresses) :: tail =>
    let sameOpcode ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site actualOpcode opcode
    have sameOpcode := sameOpcode.down
    let sameTypes ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site actualTypes types
    let sameTy ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site actualTy ty
    have sameTypes := sameTypes.down
    have sameTy := sameTy.down
    let sameOrigin ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site actualOrigin origin
    let observed ← meteredArgsRows site (sameTypes ▸ actualArgs)
    let expected ← meteredArgsRows site inputs.values
    let sameArgs ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site observed.val expected.val
    let sameChecks ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site actualChecks checks
    let logicalAddresses ← mapRows site (fun p : Sigma (MemoryPlace EarlyTy) => ⟨p.1, p.2.logical⟩) addresses
    let sameAddresses ← requireEq ⟨``InstRenames.operation, 1, by decide⟩ site actualAddresses logicalAddresses.val
    let checked ← checkDest memory site tables inputs.envAfter dst (sameTy ▸ dest)
    let ops ← meteredAppend site
      [.located origin (.op (sameTy ▸ dest) op inputs.values checks logicalAddresses.val)] inputs.loads
    return ⟨checked.envAfter, ops.val, tail, [], origins, by
        subst actualOpcode actualTypes actualTy
        have opEq : actualOp = op := @Subsingleton.elim Unit inferInstance _ _
        have vals : actualArgs = inputs.values := typedArgs_injective (by
          simpa only [observed.property, expected.property, argsRows_eq_typedArgs] using sameArgs.down)
        rw [ops.property, List.append_assoc]
        apply inputs.consumed.trans (congrArg (inputs.loads ++ ·) _)
        rw [consumed, sameOrigin.down, opEq, vals, sameChecks.down, sameAddresses.down]
        rfl, rfl, ⟨checked.static, inputs.static, addressFacts.down⟩,
      by
        rw [ops.property, logicalAddresses.property]
        exact .operation ordinary inputs.renamed checked.renamed⟩
  | _ => reject ⟨``InstRenames.operation, 1, by decide⟩ site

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
      let ho ← requireEq ⟨``InstRenames.addWithOverflow, 1, by decide⟩ site actualOrigin origin
      let hl ← requireEq ⟨``InstRenames.addWithOverflow, 1, by decide⟩ site (ht ▸ actualLhs) lhs
      let hr ← requireEq ⟨``InstRenames.addWithOverflow, 1, by decide⟩ site (ht ▸ actualRhs) rhs
      let hd ← meteredDisjoint site sum' flag
      match hd with
      | .isFalse _ => reject ⟨``SSADest.Disjoint, 1, by decide⟩ site
      | .isTrue separated =>
        return ⟨sum', flag, tail, by
          subst actualT
          have l : actualLhs = lhs := hl.down
          have r : actualRhs = rhs := hr.down
          rw [consumed, ho.down, l, r], separated⟩
    else reject ⟨``InstRenames.addWithOverflow, 1, by decide⟩ site
  | _ => reject ⟨``InstRenames.addWithOverflow, 1, by decide⟩ site

private def checkCheckedAdd (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) (t : IntTy)
    (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (flag : MemoryPlace EarlyTy (EarlyLowering slice).bool)
    (lhs rhs : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ body origins) := do
  let left ← checkRead memory site tables (.instOperand site.fn site.block idx 0) env lhs body
  let right ← checkRead memory site tables (.instOperand site.fn site.block idx 1) left.envAfter rhs left.remaining
  let add ← checkAdd site origin t left.value right.value right.remaining
  let sum ← checkDest memory site tables right.envAfter dst add.sum
  let overflow ← checkDest memory site tables sum.envAfter flag add.flag
  let rightOps ← meteredAppend site
    [.located origin (.addWithOverflow t add.sum add.flag left.value right.value)] right.loads
  let ops ← meteredAppend site rightOps.val left.loads
  return ⟨overflow.envAfter, ops.val, add.tail, [], origins, by
      rw [ops.property, rightOps.property]
      simp only [List.append_assoc]
      exact left.consumed.trans (congrArg (left.loads ++ ·)
        (right.consumed.trans (congrArg (right.loads ++ ·) add.consumed))),
    rfl, ⟨sum.static, overflow.static, left.static, right.static⟩,
    by
      rw [ops.property, rightOps.property, ← List.append_assoc]
      exact .addWithOverflow left.renamed right.renamed sum.renamed overflow.renamed add.disjoint⟩

private structure CheckedAggregate (memory : EarlyMem slice profile) (site : Occurrence)
    (env : CheckEnv slice) {ty : EarlyTy} (src : MemoryPlace EarlyTy ty) (aggregate : SSAAggregate EarlyTy ty) where
  after : CheckEnv slice
  static : PlaceChecked memory site.fn src
  renamed : AggregateRenames (language := sliceLanguage slice) (lang := EarlyLowering slice)
    env.rho src aggregate after.rho

private def checkAggregate (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn)
    (env : CheckEnv slice) {ty : EarlyTy} (src : MemoryPlace EarlyTy ty) (aggregate : SSAAggregate EarlyTy ty) :
    CheckM (CheckedAggregate memory site env src aggregate) :=
  match src, aggregate with
  | ⟨p, .materialized⟩, .materialized q => do
    let checked ← checkPlace memory site tables ⟨p, .materialized⟩
    let same ← requireEq ⟨``AggregateRenames, 1, by decide⟩ site p q
    return ⟨env, checked.down, by rw [← same.down]; exact .materialized⟩
  | ⟨⟨root, path⟩, .virtual⟩, .register reg => do
    let checked ← checkPlace memory site tables (⟨⟨root, path⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
    let binding ← meteredLookup site root env.bindings
    let bound ← requireEq ⟨``AggregateRenames, 1, by decide⟩ site binding.val (some ⟨ty, .value reg⟩)
    let after ← env.eraseWhenMetered site root (!(sliceLanguage slice).operands.isCopy ty)
    return ⟨after.val, checked.down, by
      have empty := checked.down.choose_spec.2.2.2 rfl
      change path = [] at empty
      cases empty
      have eq : after.val.rho =
          if (sliceLanguage slice).operands.isCopy ty then env.rho else updateRho env.rho root none := by
        rw [after.property]
        cases (sliceLanguage slice).operands.isCopy ty
        · exact CheckEnv.rho_erase env root
        · rfl
      rw [eq]
      exact .virtual (binding.property.symm.trans bound.down)⟩
  | _, _ => reject ⟨``AggregateRenames, 1, by decide⟩ site

private structure CheckedBindings (memory : EarlyMem slice profile) (site : Occurrence)
    (env : CheckEnv slice)
    (fields : List (FieldId × Sigma (MemoryPlace EarlyTy))) (dests : List (FieldId × Sigma (SSADest EarlyTy))) where
  after : CheckEnv slice
  static : ∀ field ∈ fields, PlaceChecked memory site.fn field.2.2
  renamed : BindingsRename (language := sliceLanguage slice) (lang := EarlyLowering slice)
    env.rho fields dests after.rho

private def checkBindings (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (env : CheckEnv slice)
    (fields : List (FieldId × Sigma (MemoryPlace EarlyTy))) (dests : List (FieldId × Sigma (SSADest EarlyTy))) :
    CheckM (CheckedBindings memory site env fields dests) :=
  match fields, dests with
  | [], [] => pure ⟨env, (fun _ h => nomatch h), .nil⟩
  | (field, ⟨ty, place⟩) :: rest, (actual, ⟨actualTy, dest⟩) :: tail => do
    tick site
    let hf ← requireEq ⟨``BindingsRename, 1, by decide⟩ site actual field
    have hf := hf.down
    let ht ← requireEq ⟨``BindingsRename, 1, by decide⟩ site actualTy ty
    have ht := ht.down
    let checked ← checkDest memory site tables env place (ht ▸ dest)
    let next ← checkBindings memory site tables checked.envAfter rest tail
    return ⟨next.after, by
      intro f h
      rcases List.mem_cons.mp h with rfl | member
      · exact checked.static
      · exact next.static f member, by
      subst actual actualTy
      exact .cons checked.renamed next.renamed⟩
  | _, _ => reject ⟨``BindingsRename, 1, by decide⟩ site

private def checkDestructure (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) {ty : EarlyTy} (src : MemoryPlace EarlyTy ty)
    (fields : List (FieldId × Sigma (MemoryPlace EarlyTy))) (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, .destructure src fields⟩ body origins) := do
  tick site
  match consumed : body with
  | .located actualOrigin (.destructure (ty := actualTy) aggregate dests) :: tail =>
    let ht ← requireEq ⟨``InstRenames.destructure, 1, by decide⟩ site actualTy ty
    have ht := ht.down
    let originEq ← requireEq ⟨``InstRenames.destructure, 1, by decide⟩ site actualOrigin origin
    let checked ← checkAggregate memory site tables env src (ht ▸ aggregate)
    let fields ← checkBindings memory site tables checked.after fields dests
    return ⟨fields.after, [.located origin (.destructure (ht ▸ aggregate) dests)], tail, [], origins,
      by subst actualTy; rw [consumed, originEq.down]; rfl, rfl,
      ⟨checked.static, fields.static⟩, .destructure checked.renamed fields.renamed⟩
  | _ => reject ⟨``InstRenames.destructure, 1, by decide⟩ site

def checkOrdinary (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (idx : Nat)
    (env : CheckEnv slice) (origin : Origin) (inst : MemoryInst (EarlyLowering slice))
    (ordinary : ¬ inst.HasResidualAdd) (body : Body slice) (origins : List Origin) :
    CheckM (OrdinaryCheck memory site idx env ⟨origin, inst⟩ body origins) :=
  match inst, ordinary with
  | .bind dst read, _ => checkTransfer memory site tables idx origin true env dst read body origins
  | .assign dst read, _ => checkTransfer memory site tables idx origin false env dst read body origins
  | .beginLifetime root, _ => checkLifetime memory site tables idx origin root true env body origins
  | .endLifetime root, _ => checkLifetime memory site tables idx origin root false env body origins
  | .op dst op args checks addresses, ordinary =>
    checkOperation memory site tables idx env origin dst op args checks addresses ordinary body origins
  | .addWithOverflow t dst flag lhs rhs, _ =>
    checkCheckedAdd memory site tables idx env origin t dst flag lhs rhs body origins
  | .call callee dst args checks, _ => checkCall memory site tables idx origin callee dst args checks env body origins
  | .destructure src fields, _ => checkDestructure memory site tables idx env origin src fields body origins

end Concrete.Memory.SSARenamingCheck
