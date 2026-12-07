import Lean.Elab.Command
import Concrete.Premises

/-!
Theorem-chain gate (R-0743 step 7d.1). For every registered key it checks, against the live
proof terms, that the end-to-end theorem is derived from a chain witness that applies each
slot's canonical stage theorem exactly once, in the descriptor's pipeline order:

1. Registry fields: every field of the sealed `Registry` is exactly one descriptor slot and
   every descriptor slot is a field (reflected from the structure).
2. Route order: each route's descriptor sequence equals both an inventory written here and the
   ordered projections extracted from the sealed route construction (`Registry.pipeline` at an
   abstract bundle, through `pipelineAppend` boundaries).
3. Keys: the registered chains cover every backend and route of the supported dispatch domain
   (reflected constructors) exactly once.
4. Witness: each spine's type is a `SlotChainProof` of the production bundle at the key's backend
   over exactly `routeSlots route`, with no hypothesis except the catalog premises the chain
   registers; unfolding only the designated adapters, its slots are the route's slots, in order,
   each proved by the slot's registered theorem, with no hypothesis among the proof's arguments
   except a registered premise at the emitter.
5. Derivation: each root's value realizes the run through the key's spine; the LCB root's
   statement is the independent `Premises.Slice0SourceToLCB`; neither the root nor the shared
   composition mentions a stage theorem or a direct pipeline-composition lemma (no bypass).
6. Orphans: every stage theorem covering a registry edge appears in some chain.
7. Gaps: every continuation gap is on the closed allow-list, LCB continues exactly through
   ISS-0159 and LLVM exactly through ISS-0156, ISS-0157 and ISS-0159, and a pinned statement
   exists as a proposition.
8. Axioms: the roots and spines depend only on propext, Quot.sound and Classical.choice.

Controls run the same checker on mutated inputs and require the targeted diagnostic: a dropped
slot, a reordered pair, an assumed slot proposition, an axiom planted behind an adapter, a
weakened contract, a same-statement export that bypasses its witness, a planted registry field,
a missing route or backend, a duplicate key, and an unregistered or widened gap.
-/

open Lean Meta Elab Command Term
open Concrete.Interfaces Concrete.Chain Concrete.Driver ConcreteSpec.StageInterface

namespace TheoremChain

/-! ## Independent inventory -/

private def lowering : List Name :=
  [`mirPasses, `lowerMemory, `memoryPasses, `buildSSA, `ssaPasses, `buildBIR, `birPasses, `emit]

/-- The expected field order of each route, written independently of the descriptor. -/
private def expectedRoute : Route → List Name
  | .checked => [`lexer, `parser, `elaborator, `admission, `lowerCore] ++ lowering
  | .unchecked => [`lexer, `parser, `elaborator, `eligibility, `typing, `lowerUnchecked] ++ lowering

private def standardAxioms : List Name := [``propext, ``Quot.sound, ``Classical.choice]

/-- Adapters the witness check may unfold to reach the slot proofs. -/
private def adapters : List Name :=
  [``Concrete.Slice0EndToEnd.checkedSpine, ``Concrete.Slice0EndToEnd.uncheckedSpine,
   ``Concrete.Slice0EndToEnd.loweringSpine, ``Concrete.Slice0EndToEnd.lcbEmit,
   ``Concrete.Slice0EndToEnd.llvmEmit]

/-- Lemmas that compose a pipeline directly; a root that names one bypasses its witness. -/
private def bypassLemmas : List Name :=
  [``Pipeline.compose, ``Pipeline.endToEnd, ``Pipeline.endToEnd_certified,
   ``registeredLCBEndToEnd, ``Registry.pipeline_validated_checked,
   ``Registry.pipeline_validated_unchecked]

/-- The shared semantic composition, which must not reach any stage theorem or compose the
pipeline itself. (`SlotChainProof.realize` composes the pipeline from the witness's own
soundness; the root check requires it.) -/
private def composition : List Name :=
  [``Concrete.Chain.checked_refines, ``Concrete.Chain.unchecked_refines,
   ``Concrete.Chain.lowering_refines]

/-- The catalog premise a chain may be conditional on, by its proposition. -/
private def premiseProposition : String → Option Name
  | "P_print" => some ``Concrete.Premises.P_registered_print
  | _ => none

/-! ## Term inspection -/

private def lastName (n : Name) : Name :=
  match n with
  | .str _ s => Name.mkSimple s
  | _ => n

/-- Unfold the named theorems and definitions wherever they head an application. -/
private def unfoldNamed (names : List Name) (e : Expr) : MetaM Expr :=
  Core.transform e (pre := fun e => do
    let .const c us := e.getAppFn | return .continue
    unless names.contains c do return .continue
    let info ← getConstInfo c
    let some value := info.value? (allowOpaque := true) | return .continue
    return .visit ((value.instantiateLevelParams info.levelParams us).beta e.getAppArgs))

/-- The slots of a witness term, in order, with each slot's proof. -/
private partial def witnessSlots (e : Expr) : MetaM (List (Name × Expr)) := do
  let e := e.headBeta
  match e.getAppFn with
  | .const ``SlotChainProof.nil _ => return []
  | .const ``SlotChainProof.cons _ =>
    let args := e.getAppArgs
    match args[6]?.map Expr.getAppFn with
    | some (Expr.const slot _) => return (lastName slot, args[8]!) :: (← witnessSlots args[9]!)
    | _ => throwError "a slot is not a constructor"
  | f => throwError "the witness is not a slot chain at {f}"

/-- The registry fields a sealed pipeline term reads, in order, unfolding the route
construction and keeping each folded pass block as its field. -/
private partial def sealedFields (e : Expr) : MetaM (List Name) := do
  let e ← whnfCore e
  match e.getAppFn with
  | .const ``Pipeline.done _ => return []
  | .const ``Pipeline.next _ =>
    let stage := e.getAppArgs[4]!
    let field := match stage.getAppFn with
      | .const ``AdmissionEntry.toStage _ => `admission
      | .const c _ => lastName c
      | _ => `unknown
    return field :: (← sealedFields e.getAppArgs[5]!)
  | .const ``pipelineAppend _ =>
    return (← sealedFields e.getAppArgs[3]!) ++ (← sealedFields e.getAppArgs[4]!)
  | .const c _ =>
    if (`Concrete.Interfaces.Registry).isPrefixOf c && lastName c != `pipeline then
      return [lastName c]
    let info ← getConstInfo c
    let some value := info.value? | throwError "cannot unfold {c} in the sealed route"
    sealedFields ((value.instantiateLevelParams info.levelParams e.getAppFn.constLevels!).beta
      e.getAppArgs)
  | .proj _ i s =>
    let s ← whnf s
    sealedFields s.getAppArgs[s.getAppNumArgs - (1 - i)]!
  | f => throwError "unexpected sealed route term {f}"

private def routeExpr : Route → Expr
  | .checked => mkConst ``Route.checked
  | .unchecked => mkConst ``Route.unchecked

private def backendExpr : BackendKind → Expr
  | .lcb => mkConst ``BackendKind.lcb
  | .llvm => mkConst ``BackendKind.llvm

/-! ## The checker -/

/-- The checker's inputs; controls mutate them. -/
structure Inputs where
  fields : Array Name
  chains : List ChainEntry
  binding : Concrete.Driver.InstanceKey → AnySlot → Name
  allowed : List String
  roots : List Name := []
  coverage : List Concrete.Premises.StageCoverage := Concrete.Premises.stageCoverage

private def fail {α : Type} (message : String) : MetaM (Except String α) := return .error message

private def checkFields (fields : Array Name) : MetaM (Except String Unit) := do
  let slots := allSlots.map (·.slot.field)
  for field in fields do
    unless (slots.filter (· == field)).length == 1 do
      return .error s!"{field}: unclassified registry field"
  for slot in slots do
    unless fields.contains slot do return .error s!"{slot}: descriptor slot is no registry field"
  return .ok ()

private def checkRoutes : MetaM (Except String Unit) := do
  for route in [Route.checked, Route.unchecked] do
    let descriptor := (routeSlots route).fields
    unless descriptor == expectedRoute route do
      return .error s!"route order: the descriptor differs from the expected inventory"
    let sealed ← withLocalDeclD `slice (mkConst ``Slice) fun slice =>
      withLocalDeclD `profile (mkConst ``Profile) fun profile => do
        let passesTy := mkApp2 (mkConst ``Passes) slice profile
        withLocalDeclD `passes passesTy fun passes => do
          let pipeline := mkApp4 (mkConst ``RoutePipeline.pipeline) slice profile (routeExpr route)
            (mkApp4 (mkConst ``Registry.pipeline) slice profile passes (routeExpr route))
          sealedFields pipeline
    unless sealed == descriptor do
      return .error s!"route order: the sealed construction reads {sealed}"
  return .ok ()

private def backendCtor : BackendKind → Name
  | .lcb => ``BackendKind.lcb
  | .llvm => ``BackendKind.llvm

private def routeCtor : Route → Name
  | .checked => ``Route.checked
  | .unchecked => ``Route.unchecked

private def checkKeys (chains : List ChainEntry) : MetaM (Except String Unit) := do
  let backends := (← getConstInfoInduct ``BackendKind).ctors
  let routes := (← getConstInfoInduct ``Route).ctors
  for b in backends do
    for r in routes do
      let matching := chains.filter fun e =>
        e.key.slice == slice0 && backendCtor e.key.backend == b && routeCtor e.key.route == r
      match matching.length with
      | 0 => return .error s!"missing chain for {lastName b} {lastName r}"
      | 1 => pure ()
      | _ => return .error s!"duplicate chain for {lastName b} {lastName r}"
  unless chains.length == backends.length * routes.length do
    return .error "a chain outside the supported dispatch domain"
  return .ok ()

/-- Check one witness: its statement, then its slots and their proofs. -/
private def checkSpine (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? entry.spine | fail s!"{entry.spine}: no such witness"
  let some value := info.value? (allowOpaque := true) | fail s!"{entry.spine}: no proof term"
  let allowedPremises := entry.premises.filterMap premiseProposition
  -- The statement: implicit profile parameters, then exactly the registered premises.
  let statement ← forallTelescope info.type fun xs concl => do
    let mut premiseVars : Array Expr := #[]
    for x in xs do
      let ty ← whnfR (← inferType x)
      if ty.isConstOf ``Nat || ty.isConstOf ``Concrete.Backend.LCB.Target then continue
      match (← inferType x).getAppFn with
      | .const c _ =>
        if allowedPremises.contains c then premiseVars := premiseVars.push x; continue
        return Except.error s!"{entry.spine}: hypothesis of type {← ppExpr (← inferType x)}"
      | _ => return .error s!"{entry.spine}: hypothesis of type {← ppExpr (← inferType x)}"
    unless premiseVars.size == allowedPremises.length do
      return .error s!"{entry.spine}: registered premises {entry.premises} are not hypotheses"
    unless concl.isAppOfArity ``SlotChainProof 6 do
      return .error s!"{entry.spine}: not a chain witness"
    let passes := concl.getAppArgs[2]!
    unless passes.isAppOfArity ``Concrete.Slice0EndToEnd.passes 1 do
      return .error s!"{entry.spine}: not a witness for the production bundle"
    let profile ← whnf (passes.getAppArgs[0]!)
    unless profile.isAppOfArity ``Profile.mk 5 && profile.getAppArgs[0]! == backendExpr entry.key.backend do
      return .error s!"{entry.spine}: not at a profile of the key's backend"
    let seq := concl.getAppArgs[5]!
    unless seq == mkApp (mkConst ``routeSlots) (routeExpr entry.key.route) do
      return .error s!"{entry.spine}: index failure, the witness is over {← ppExpr seq}, not the route's slot sequence"
    return .ok ()
  if let .error e := statement then return .error e
  -- The proof: the route's slots in order, each by its registered theorem.
  lambdaTelescope value fun xs body => do
    let body ← unfoldNamed adapters body
    let slots ← try witnessSlots body catch e => return .error s!"{entry.spine}: {← e.toMessageData.toString}"
    let expected := (routeSlots entry.key.route).slots
    unless slots.map (·.1) == expected.map (·.slot.field) do
      return .error s!"{entry.spine}: slot order {slots.map (·.1)}"
    for ((field, proof), slot) in slots.zip expected do
      let theoremName := inputs.binding entry.key slot
      let proof := proof.headBeta
      if proof.isFVar then
        return .error s!"{entry.spine}: {field} is an assumed hypothesis, expected {theoremName}"
      unless proof.getAppFn.isConstOf theoremName do
        return .error s!"{entry.spine}: {field} is proved by {proof.getAppFn}, expected {theoremName}"
      let premiseUse := field == `emit && !entry.premises.isEmpty
      for x in xs do
        let ty ← whnfR (← inferType x)
        if ty.isConstOf ``Nat || ty.isConstOf ``Concrete.Backend.LCB.Target then continue
        if proof.containsFVar x.fvarId! then
          let isPremise := (← inferType x).getAppFn.constName?.any allowedPremises.contains
          unless premiseUse && isPremise do
            return .error s!"{entry.spine}: {field}'s proof uses a hypothesis"
    return .ok ()

/-- Check one root: its derivation through the spine, its statement, and no bypass. -/
private def checkRoot (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? entry.root | fail s!"{entry.root}: no such theorem"
  let some value := info.value? (allowOpaque := true) | fail s!"{entry.root}: no proof term"
  let used := value.getUsedConstants
  unless used.contains entry.spine && used.contains ``SlotChainProof.realize do
    return .error s!"{entry.root}: bypasses its witness {entry.spine}"
  let stageTheorems := inputs.chains.flatMap fun c => allSlots.map (inputs.binding c.key)
  for c in used do
    if stageTheorems.contains c || bypassLemmas.contains c then
      return .error s!"{entry.root}: bypasses its witness through {c}"
  if entry.key.backend == .lcb then
    unless ← isDefEq info.type (mkConst ``Concrete.Premises.Slice0SourceToLCB) do
      return .error s!"{entry.root}: its statement is not Slice0SourceToLCB"
  return .ok ()

private def checkComposition (inputs : Inputs) : MetaM (Except String Unit) := do
  let stageTheorems := inputs.chains.flatMap fun c => allSlots.map (inputs.binding c.key)
  for name in composition do
    let some value := (← getConstInfo name).value? (allowOpaque := true) | return .error s!"{name}: no value"
    for c in value.getUsedConstants do
      if stageTheorems.contains c || bypassLemmas.contains c then
        return .error s!"{name}: the shared composition reaches {c}"
  return .ok ()

private def checkOrphans (inputs : Inputs) : MetaM (Except String Unit) := do
  for entry in inputs.coverage do
    let some s := allSlots.find? (·.slot.field == entry.field) | return .error s!"{entry.field}: no slot"
    if let .stage _ := s.slot.kind then
      for name in entry.theoremNames do
        let used := inputs.chains.any fun c =>
          (routeSlots c.key.route).slots.any fun t =>
            t.slot.field == s.slot.field && inputs.binding c.key t == name
        unless used do return .error s!"{name}: registered stage theorem absent from every chain"
  return .ok ()

private def checkGaps (inputs : Inputs) : MetaM (Except String Unit) := do
  for entry in inputs.chains do
    let issues := entry.continuation.filterMap fun
      | .gap issue _ _ => some issue
      | .premise _ => none
    for issue in issues do
      unless inputs.allowed.contains issue do
        return .error s!"{entry.spine}: unregistered gap {issue}"
    let expected := match entry.key.backend with
      | .lcb => ["ISS-0159"]
      | .llvm => ["ISS-0156", "ISS-0157", "ISS-0159"]
    unless issues == expected do
      return .error s!"{entry.spine}: widened or missing gaps {issues}"
    for link in entry.continuation do
      if let .gap issue _ (some statement) := link then
        let some info := (← getEnv).find? statement | return .error s!"{issue}: no statement {statement}"
        unless ← isProp info.type <||> (pure info.type.isSort) do
          return .error s!"{issue}: {statement} is not a proposition"
  return .ok ()

private def checkAxioms (names : List Name) : MetaM (Except String Unit) := do
  for name in names do
    for ax in ← collectAxioms name do
      unless standardAxioms.contains ax do
        return .error s!"{name}: depends on axiom {ax}"
  return .ok ()

/-- The whole gate. -/
def check (inputs : Inputs) : MetaM (Except String Unit) := do
  let steps : List (MetaM (Except String Unit)) :=
    [checkFields inputs.fields, checkRoutes, checkKeys inputs.chains,
     checkComposition inputs, checkOrphans inputs, checkGaps inputs] ++
    inputs.chains.map (checkSpine inputs) ++ [checkAxioms (inputs.chains.map (·.spine))] ++
    inputs.chains.map (checkRoot inputs) ++
    [checkAxioms (inputs.roots ++ inputs.chains.map (·.root))]
  for step in steps do
    if let .error message ← step then return .error message
  return .ok ()

end TheoremChain

/-! ## Control declarations -/

namespace TheoremChainControls

open Concrete.Slice0EndToEnd

/-- A sequence with the empty SSA pass block dropped: well typed, but not the route. -/
def droppedSlots : SlotSeq .source .output :=
  .cons .lexer <| .cons .parser <| .cons .elaborator <| .cons .admission <| .cons .lowerCore <|
  .cons .mirPasses <| .cons .lowerMemory <| .cons .memoryPasses <| .cons .buildSSA <|
  .cons .buildBIR <| .cons .birPasses <| .cons .emit .nil

theorem droppedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) droppedSlots :=
  .cons (slot := .lexer) (Concrete.Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Concrete.Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Concrete.Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (Concrete.IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Concrete.Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (passes_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified _ .memory) <|
  .cons (slot := .buildSSA) (Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
  .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified _ .bir) <|
  .cons (slot := .emit) lcbEmit .nil

/-- The checked LCB spine with the SSA construction's contract assumed. -/
theorem assumedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (ssa : Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .buildSSA) :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  .cons (slot := .lexer) (Concrete.Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Concrete.Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Concrete.Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (Concrete.IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Concrete.Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (passes_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified _ .memory) <|
  .cons (slot := .buildSSA) ssa <|
  .cons (slot := .ssaPasses) (passes_certified _ .ssa) <|
  .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified _ .bir) <|
  .cons (slot := .emit) lcbEmit .nil

/-- An adapter that hides a planted axiom behind the SSA construction's slot. -/
axiom plantedSSA : ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat},
  Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .buildSSA

theorem plantedAdapter {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .buildSSA := plantedSSA

theorem plantedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  .cons (slot := .lexer) (Concrete.Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Concrete.Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Concrete.Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (Concrete.IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Concrete.Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (passes_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified _ .memory) <|
  .cons (slot := .buildSSA) plantedAdapter <|
  .cons (slot := .ssaPasses) (passes_certified _ .ssa) <|
  .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified _ .bir) <|
  .cons (slot := .emit) lcbEmit .nil

/-- The checked LCB theorem's statement proved without its witness: the route is composed
directly from the stage theorems. -/
theorem bypassRefines {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) .checked).run
      input = .ok output) :
    Concrete.Chain.SourceToLCB (passes (LCBProfile target maxSlots maxStack maxWork)) input output := by
  have validated := Registry.pipeline_validated_checked (passes (LCBProfile target maxSlots maxStack maxWork))
    (Concrete.Frontend.Validate.lexer_validated _ rfl) (Concrete.Frontend.Validate.parser_validated _)
    (Concrete.Frontend.Validate.elaborator_validated _ rfl)
    (Concrete.IntegratedCore.admission_validated _ rfl) (Concrete.IntegratedCore.lowerCore_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.Memory.Validate.lowerMemory_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.Memory.ReferenceSSA.buildSSA_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.BIR.Build.build_registered_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.Backend.ValidateEmit.emit_validated _ rfl)
  have corresponds := Pipeline.endToEnd _ _ validated
    (Registry.pipeline_trusted_of_lcb _ _ rfl) (ready ran) ran
  have corresponds : ((Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork))
      .checked).pipeline).Corresponds input output := corresponds
  rw [← assemble_routeSlots] at corresponds
  exact Concrete.Chain.checked_refines rfl rfl ((SlotSeq.corresponds_iff _ _ _ _).mp corresponds)

end TheoremChainControls

/-! ## Run -/

open TheoremChain in
#eval show CommandElabM Unit from liftTermElabM do
  let base : Inputs :=
    { fields := getStructureFields (← getEnv) ``Registry, chains := chains,
      binding := fun key s => slotTheorem key.backend s.slot, allowed := gapAllowList }
  if let .error message ← check base then throwError message
  -- Controls: the same checker on mutated inputs, each failing at its targeted obligation.
  let withSpine := fun key spine => base.chains.map fun e =>
    if e.key == key then { e with spine := spine } else e
  let withRoot := fun key root => base.chains.map fun e =>
    if e.key == key then { e with root := root } else e
  let lcbChecked : Concrete.Driver.InstanceKey := ⟨slice0, .lcb, .checked⟩
  let plantedBinding := fun (key : Concrete.Driver.InstanceKey) (s : AnySlot) =>
    if key == lcbChecked && s.slot.field == `buildSSA then ``TheoremChainControls.plantedAdapter
    else slotTheorem key.backend s.slot
  let editChain := fun key (f : ChainEntry → ChainEntry) => base.chains.map fun e =>
    if e.key == key then f e else e
  let controls : List (String × Inputs × String) := [
    ("a dropped slot", { base with chains := withSpine lcbChecked ``TheoremChainControls.droppedSpine },
      "droppedSpine: index failure"),
    ("an assumed slot proposition",
      { base with chains := withSpine lcbChecked ``TheoremChainControls.assumedSpine },
      "assumedSpine: hypothesis of type"),
    ("an axiom planted behind an adapter",
      { base with chains := withSpine lcbChecked ``TheoremChainControls.plantedSpine,
                  binding := plantedBinding },
      "plantedSpine: depends on axiom TheoremChainControls.plantedSSA"),
    ("a same-statement export that bypasses its witness",
      { base with chains := withRoot lcbChecked ``TheoremChainControls.bypassRefines },
      "bypassRefines: bypasses its witness"),
    ("a planted registry field", { base with fields := base.fields.push `planted },
      "planted: unclassified registry field"),
    ("a missing route", { base with chains := base.chains.filter (·.key != lcbChecked) },
      "missing chain for lcb checked"),
    ("a missing backend", { base with chains := base.chains.filter (·.key.backend != .llvm) },
      "missing chain for llvm checked"),
    ("an orphan registered stage theorem",
      { base with coverage := base.coverage.map fun e =>
          if e.field == `lexer then { e with theoremNames := e.theoremNames ++
            [``Concrete.Frontend.Validate.lexer_validated] } else e },
      "Concrete.Frontend.Validate.lexer_validated: registered stage theorem absent from every chain"),
    ("a duplicate key", { base with chains := base.chains ++ base.chains.take 1 },
      "duplicate chain for"),
    ("an unregistered gap",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation ++ [.gap "ISS-XXXX" "planted" none] } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: unregistered gap ISS-XXXX"),
    ("a widened gap",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation ++ [.gap "ISS-0156" "widened" none] } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: widened or missing gaps")]
  for (what, inputs, diagnostic) in controls do
    let .error message ← check inputs
      | throwError "theorem chain accepted {what}"
    unless (message.splitOn diagnostic).length > 1 do
      throwError "theorem chain control {what}: expected {diagnostic}, got {message}"
    IO.println s!"ok   control: the theorem chain rejects {what}"
  -- A reordered pair and a weakened contract do not elaborate as witnesses of the route.
  let elabFails := fun (what : String) (stx : TermElabM Syntax) => do
    let failed ← try
        let _ ← withoutErrToSorry (elabTermAndSynthesize (← stx) none)
        pure false
      catch e =>
        let message ← e.toMessageData.toString
        unless (message.splitOn "mismatch").length > 1 do
          throwError "theorem chain control {what}: unexpected error {message}"
        pure true
    unless failed do throwError "theorem chain accepted {what}"
    IO.println s!"ok   control: the theorem chain rejects {what}"
  elabFails "a reordered stage" `(term|
    (show SlotChainProof (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) loweringSlots from
      .cons (slot := .mirPasses) (Concrete.Slice0EndToEnd.passes_certified _ .mir) <|
      .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
      .cons (slot := .memoryPasses) (Concrete.Slice0EndToEnd.passes_certified _ .memory) <|
      .cons (slot := .ssaPasses) (Concrete.Slice0EndToEnd.passes_certified _ .ssa) <|
      .cons (slot := .buildSSA) (Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
      .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
      .cons (slot := .birPasses) (Concrete.Slice0EndToEnd.passes_certified _ .bir) <|
      .cons (slot := .emit) Concrete.Slice0EndToEnd.lcbEmit .nil))
  -- The weakened SSA evidence keeps the successful run and formation (the output invariant)
  -- and omits behavioral success.
  elabFails "a weakened contract" `(term|
    (show SlotChainProof (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) loweringSlots from
      .cons (slot := .mirPasses) (Concrete.Slice0EndToEnd.passes_certified _ .mir) <|
      .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
      .cons (slot := .memoryPasses) (Concrete.Slice0EndToEnd.passes_certified _ .memory) <|
      .cons (slot := .buildSSA)
        (show ∀ memory ssa, (registry (Concrete.Slice0EndToEnd.passes
            (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1))).buildSSA.inputInvariant memory →
          Concrete.Contracts.Graph (registry (Concrete.Slice0EndToEnd.passes
            (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1))).buildSSA.run memory ssa →
          (registry (Concrete.Slice0EndToEnd.passes
            (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1))).buildSSA.outputInvariant ssa from
          fun memory ssa ready ran =>
            ((Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl).1.1 memory ssa ready ran).1) <|
      .cons (slot := .ssaPasses) (Concrete.Slice0EndToEnd.passes_certified _ .ssa) <|
      .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
      .cons (slot := .birPasses) (Concrete.Slice0EndToEnd.passes_certified _ .bir) <|
      .cons (slot := .emit) Concrete.Slice0EndToEnd.lcbEmit .nil))
  IO.println "ok   theorem chain: every registered route and backend derives its theorem from its ordered witness"
