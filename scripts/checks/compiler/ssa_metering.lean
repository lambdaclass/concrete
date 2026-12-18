import Lean.Compiler.CSimpAttr
import Lean.Compiler.IR.CompilerM
import Lean.Compiler.ImplementedByAttr
import Lean.Compiler.LCNF.DependsOn
import Lean.Compiler.LCNF.PhaseExt
import Lean.Compiler.LCNF.ToDecl
import Lean.Elab.Command
import Lean.Meta

open Lean Meta Elab Command

/-!
# SSA and specification metering audit

Threat model. The audit is tooling over reviewed sources: it looks for accidental unmetered work,
meaning a traversal, comparison, loop or budget run that an honest writer of the checker, of
zero-sized discovery or of the specification could write without noticing that it is not paid
for. It does not claim to catch a construction built to evade it. A hole in the audit can weaken
the compiler's resource bound; it cannot make a wrong theorem pass (owner risk rule 2026-11-20).
The accepted residual constructions, each deliberately adversarial under this model, are listed at
the end of this header and tracked as ISS-0175.

The audit walks every constant reachable from each root (`productionRoots`) and reports any
operation whose work is not paid for by the budget the root runs under. The world is closed:
`classify` admits each reached constant as a scanned definition (project code, a match or
no-confusion auxiliary, a projection function, or a listed toolchain definition), a reviewed
primitive, a constructor, a type former or a non-recursive case analysis, and reports anything
else, including `opaque` and `partial` constants, the `while`/`repeat` loop, natively implemented
constants that are not listed, axioms and every unlisted toolchain definition. The code the audit
reads is the code that runs: a constant it does not scan (a reviewed or toolchain primitive, a
constructor, a recursor or a per-site allowance), and a budget wrapper, must not be replaced by
`@[csimp]` (a scanned definition reaches its replacement), except the two reviewed tail-recursive
replacements of bounded allowances (`allowanceReplacement`), and the case analysis and projections
of a natively represented type (`nativeBacked`: `Array`, `String`, `ByteArray`, ...) are
reported, since they compile to a native conversion. The trust ban refuses `@[csimp]`,
`@[implemented_by]` and `@[extern]` in the project outside a reviewed list. Instance and
typeclass arguments are scanned like other arguments. A budgeted action (`WorkM` or `CheckM`)
held as data is reported (`SSAMetering.storedAction`): passed to a constructor, to any callee at
a parameter its own type declares as a type variable or container (`WorkM.pure`, `CheckM.pure`,
the `pure` of a `WorkPlan`, a generic project helper), to a toolchain function other than a
runner, to a definition other than a reviewed primitive at a parameter typed by the callee's own
monad parameter (`holdsAction`), or held among the operands of a delayed partial application; and
any value whose type holds an action as data (`actionContainer`: `Option (WorkM α)`,
`Except ε (WorkM α)`, a list of checks, `WorkM (WorkM α)`), whatever builds it, such as a map of
an action-returning function. A specification action, which is strict, bound by a `let` or a
parameter that some path of its scope does not read is reported (`SSAMetering.discardedAction`,
`readsOnEveryPath`): an action must be run on every path or not created.
The budget wrappers each run one check at a single pinned site (`pinnedRun`): the renaming checks
from their profile's whole budget, and zero-sized discovery from the work handed to it, which on
the registered route is what the renaming check left (`Driver/Slice1.ssaStage_one_budget` proves
that composition; the audit pins only the wrapper's shape). Every other run of a check is
reported.

What the audit trusts by review rather than by scanning, each with its reason where it is listed:
the metered primitives of the checker and the specification (`reviewedPrimitive`), whose bodies
are not scanned; the toolchain primitives (`toolchainPrimitives`); the per-site allowances
(`reviewedRecursion`, `boundedDependency`) and the toolchain's replacements of two of them
(`allowanceReplacement`); and the equality dictionaries a metered equality pays
for (`paidEqualityInstances`). At the positions where a reviewed operation or constructor takes a
specification function (`specificationArgument`), the argument is accepted unscanned only when
that is mechanical: the compiler drops the parameter at a saturated call (`compiledUnused`, read
from the compiled declaration), or the argument is delayed by construction (`delayedArgument`: a
literal lambda, a local, or a partial application whose operands are scanned). At a constructor
the field's projection must be denied, so no audited code calls the stored function; at a
reviewed operation's parameter (`WorkPlan.findWith`'s `accepts`, `meteredMap`'s `f`, ...), that
the operation does not run the delayed argument unpaid rests on the review of that operation,
not on a mechanical check. Any other argument there is computed, and scanned.
The width of Nat and Int operands is budgeted separately from traversal.

Accepted residual constructions (ISS-0175, adversarial under the threat model above):
- a custom `OfNat` instance at the numeral capacity of an empty array (`numeral` accepts
  `OfNat.ofNat Nat n inst` for any `inst`), whose field can hide work;
- an inline `EqualityWork` dictionary that charges nothing, passed beside a reviewed equality
  dictionary to a metered equality (`paidEqualityDictionary` scans it but does not require it to
  be a reviewed instance);
- an under-applied `Lean.Name.mkStrN`, which `nameLiteral` takes for a name literal;
- work in a closed expression (no locals) whose projection `configurationValue` reduces, whose
  cost is a constant independent of the input;
- extra arguments of an equality transport (`transportValue`), which skip the state checks of a
  call;
- calls through a function-valued root parameter, such as the carrier's operand evaluator
  (`language.operands.eval`), whose implementation the caller supplies and the audit does not
  classify;
- an instance in a tree of instances (`instanceTree`) whose value is a non-constructor constant
  application, or a multi-field instance with a value parameter whose unselected fields do work:
  only the selected field is scanned, and the head is not required to be a constructor;
- a `@[csimp]` attribute added in a project module to a theorem declared outside the three
  libraries: the trust ban's attribute section selects `@[csimp]` entries by the module of the
  theorem, not by the module that added the attribute; and `Main.lean`, outside the three
  libraries, is checked for `@[implemented_by]` and `@[extern]` only lexically.
-/

namespace SSAMetering

-- Helpers for the planted controls, generic in the state type as in the reviewers'
-- reproducers. They are reached only from controls planted in zero-sized discovery.
namespace Probe

/-- Run a state-passing action from a chosen state, for any state type. -/
def runFrom {σ ε α : Type} (action : StateT σ (Except ε) α) (state : σ) : Except ε α :=
  (action state).map Prod.fst

/-- Forge the next state of a state-passing action, for any state type. -/
def forge {σ ε : Type} (next : σ → σ) : StateT σ (Except ε) Unit :=
  fun state => .ok ((), next state)

/-- A state-passing action whose construction the audit does not see. -/
noncomputable def opaqueAction : StateT Nat (Except Unit) Unit :=
  Classical.choice ⟨fun state => .ok ((), state)⟩

open Concrete.Memory.SSARenamingCheck in
/-- A budget transition whose construction the audit does not see, chosen with the proof field
`CheckM` requires beside a step. -/
noncomputable def opaqueMetered : { step : Nat → Except CheckFailure (Unit × Nat) //
    ∃ units out, Meters step units out } :=
  Classical.choice ⟨⟨fun state => .ok ((), state), 0, .ok (), fun _ _ => rfl, nofun, nofun⟩⟩

noncomputable def opaqueStep : Nat → Except Concrete.Memory.SSARenamingCheck.CheckFailure (Unit × Nat) :=
  opaqueMetered.1

/-- A proof is not scanned, so a planted constructor reports only the constructor. -/
theorem opaqueStep_metered : ∃ units out, Concrete.Memory.SSARenamingCheck.Meters opaqueStep units out :=
  opaqueMetered.2

open Concrete.Memory.SSARenamingCheck in
section
variable (site : Concrete.Interfaces.Occurrence)

/-- A `partial def`: the kernel sees an opaque constant, the compiler a recursive loop. -/
partial def spin (n acc : Nat) : Nat := if Nat.ble n 0 then acc else spin (n - 1) (acc + 1)

/-- A `while` loop in the checker's monad that never ticks. -/
def whileCheck (n : Nat) : CheckM Nat := do
  let mut k := n
  while !Nat.ble k 0 do
    k := k - 1
  return k

/-- A `repeat` loop under `Id.run`. -/
def repeatCount (n : Nat) : Nat := Id.run do
  let mut k := n
  repeat
    if Nat.ble k 0 then break
    k := k - 1
  return k

/-- A Boolean equality dictionary that also reverses the rows it captured. -/
def reversingEq {α : Type} (rows : List α) : DecidableEq Bool := fun x y =>
  if rows.reverse.isEmpty then Bool.decEq x y else Bool.decEq x y

/-- A Boolean equality dictionary that runs a check from a budget of its own. -/
def runningEq : DecidableEq Bool := fun x y =>
  match (tick site).run 1000000 with
  | .ok _ => Bool.decEq x y
  | .error _ => Bool.decEq x y

/-- A constant the audit cannot classify. -/
opaque unknown : Nat → Nat

/-- The loop the compiler runs for `disguised`. -/
def disguisedLoop (n : Nat) : Nat := spin n 0

/-- A safe definition whose kernel value is constant, but whose compiled code is a loop. -/
@[implemented_by disguisedLoop] def disguised (_ : Nat) : Nat := 0

/-- Metered code that receives a runner of checks: it runs `check` from the runner's budget,
then charges it again to the running budget. -/
def useRunner {α : Type} (run : CheckM α → Except CheckFailure (α × Nat)) (check : CheckM α) :
    CheckM α := do
  let _ := run check
  check

/-- The `map` field of an inline `Functor Option` dictionary. -/
def mapOption {α β : Type} (f : α → β) (x : Option α) : Option β := x.map f

/-- The `mapConst` field of an inline `Functor Option` dictionary: it reverses the rows it
captured, whether or not `Functor.map` uses it. -/
def reversingMapConst {γ : Type} (rows : List γ) {α β : Type} (a : α) (x : Option β) : Option α :=
  if rows.reverse.isEmpty then x.map fun _ => a else x.map fun _ => a

end

section
open Concrete.Memory.SSARenamingCheck Concrete.Interfaces

-- Reached through `candidates` by the `reaches` controls, one finding each.

-- Specification positions.

/-- A plan whose specification is computed where the plan is built: a partial application of
`Function.const` evaluates its operand, the reversed rows. -/
def computedSpec {γ : Type} (site : Occurrence) (rows : List γ) : WorkPlan (List γ) :=
  ⟨Function.const Unit rows.reverse, reverseRows site rows⟩

/-- A plan whose specification runs a check from a budget of its own where the plan is built. -/
def runningSpec (site : Occurrence) : WorkPlan Unit :=
  ⟨Function.const Unit (Function.const (Except CheckFailure (Unit × Nat)) () ((tick site).run 1000000)),
    pure ⟨(), rfl⟩⟩

/-- A specification closure whose captured value is computed before the closure is built. -/
def letSpec {γ : Type} (site : Occurrence) (rows : List γ) : WorkPlan (List γ) :=
  ⟨let backwards := rows.reverse; fun () => backwards, reverseRows site rows⟩

/-- A program renaming whose witness function is computed where the renaming is built. -/
def computedWitness {language : ConcreteSpec.StageInterface.CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {γ : Type} (rows : List γ)
    (memory : Memory lang profile) (ssa : SSA lang profile)
    {renames : ConcreteSpec.Core.FnId → MemoryBlock lang →
      Concrete.Memory.SSARenaming.RenamingWitness _ lang.literal → Prop}
    (witness : ConcreteSpec.Core.FnId → Concrete.Memory.SSARenaming.RenamingWitness _ lang.literal)
    (header : ssa.project = memory.project ∧ ssa.entry = memory.entry ∧
      ssa.layouts = memory.layouts ∧ ssa.signatures = memory.signatures ∧
      ssa.declarations = memory.declarations)
    (compat : ∀ fn, (memory.graphAt fn).isSome →
      Concrete.Memory.SSARenaming.FrameCompat (language := language) memory ssa fn)
    (defined : ∀ fn, (memory.graphAt fn).isSome = (ConcreteSpec.Core.AList.lookup ssa.functions fn).isSome)
    (renamingOf : ∀ fn graph, memory.graphAt fn = some graph →
      ∀ block ∈ graph.blocks.toList, renames fn block (witness fn)) :
    Concrete.Memory.SSARenaming.ProgramRenaming memory ssa renames :=
  ⟨(rows.reverse, witness).2, header, compat, defined, renamingOf⟩

/-- A key whose path function is computed where the dictionary is built. -/
@[instance_reducible] def computedKey {γ : Type} (rows : List γ) : DistinctKey Bool :=
  ⟨(rows.reverse, fun b => [b]).2, fun same => List.cons.inj same |>.1,
    fun _ b => pure ⟨[b], rfl⟩⟩

/-- A partial application of a metered map: the compiler keeps its specification function in the
closure, so the computed function is evaluated. -/
def partialMap {γ : Type} (site : Occurrence) (rows : List γ) :=
  some (meteredMap (α := Nat) site (if rows.reverse.isEmpty then id else id))

/-- A search whose acceptance test, a kept closure, captures a value computed before it. -/
def letAccepts {γ : Type} (site : Occurrence) (rows : List γ) :=
  WorkPlan.findWith site (let backwards := rows.reverse; fun (_ : γ) => backwards.isEmpty)
    (fun _ => pure ⟨rows.isEmpty, by simp⟩) rows

-- Held actions.

/-- A monomorphic holder of a specification action. -/
structure ActionBox (γ : Type) where
  action : ConcreteSpec.WorkM (List γ)

def boxedAction {γ : Type} (rows : List γ) : ActionBox γ := ⟨ConcreteSpec.WorkM.reverse rows⟩

def sigmaAction {γ : Type} (rows : List γ) : Σ _ : Nat, ConcreteSpec.WorkM (List γ) :=
  ⟨0, ConcreteSpec.WorkM.reverse rows⟩

def partialCons {γ : Type} (rows : List γ) : List (ConcreteSpec.WorkM (List γ)) :=
  id (@List.cons (ConcreteSpec.WorkM (List γ))) (ConcreteSpec.WorkM.reverse rows) []

def letCons {γ : Type} (rows : List γ) : List (ConcreteSpec.WorkM (List γ)) :=
  let cons := @List.cons (ConcreteSpec.WorkM (List γ))
  cons (ConcreteSpec.WorkM.reverse rows) []

def heldCheck (site : Occurrence) : Option (CheckM Unit) := some (tick site)

-- Actions held by generic code: the callee's parameter is a type variable, so its own scan sees no
-- action (`holdsAction`, by the parameter's declared type).

/-- A generic pair helper of the project. -/
def pairUp {α : Type} (x : α) : α × Nat := (x, 0)

/-- A generic singleton helper of the project. -/
def singletonOf {α : Type} (x : α) : List α := [x]

/-- A generic helper whose result does not mention its argument's type. -/
def ignoring {α β : Type} (value : β) (_ : α) : β := value

def helperHeld {γ : Type} (rows : List γ) : ConcreteSpec.WorkM (List γ) × Nat :=
  pairUp (ConcreteSpec.WorkM.reverse rows)

def singletonHeld {γ : Type} (rows : List γ) : List (ConcreteSpec.WorkM (List γ)) :=
  singletonOf (ConcreteSpec.WorkM.reverse rows)

def ignoredHeld {γ : Type} (rows : List γ) : Nat :=
  ignoring 0 (ConcreteSpec.WorkM.reverse rows)

def pureHeld {γ : Type} (rows : List γ) : ConcreteSpec.WorkM (ConcreteSpec.WorkM (List γ)) :=
  ConcreteSpec.WorkM.pure (ConcreteSpec.WorkM.reverse rows)

def checkPureHeld (site : Occurrence) : CheckM (CheckM Unit) := CheckM.pure (tick site)

def planPureHeld (site : Occurrence) : WorkPlan (CheckM Unit) := pure (tick site)

-- A container of actions built by a map of an action-returning function (`actionContainer`).

def optionMapHeld {γ : Type} (rows : Option (List γ)) : Bool :=
  (rows.map ConcreteSpec.WorkM.reverse).isSome

def exceptMapHeld {γ : Type} (rows : Except Nat (List γ)) :
    Except Nat (ConcreteSpec.WorkM (List γ)) :=
  rows.map ConcreteSpec.WorkM.reverse

def mapRowsHeld (site : Occurrence) (rows : List Nat) :
    CheckM { result : List (CheckM Unit) // result = rows.map fun _ => tick site } :=
  mapRows site (fun _ => tick site) rows

/-- A closure that keeps its first argument and ignores its second. -/
def keepFirst {α β : Type} (value : β) (_ : α) : Unit → β := fun _ => value

/-- A delayed specification whose partial application holds an action among its operands. -/
def delayedHeld {γ : Type} (rows : List γ) : WorkPlan (List γ) :=
  ⟨keepFirst rows (ConcreteSpec.WorkM.reverse rows), pure ⟨rows, rfl⟩⟩

-- A strict action computed above a branch that drops it (`readsOnEveryPath`).

def branchDropped {γ : Type} (rows : List γ) : ConcreteSpec.WorkM (List γ) :=
  let backwards := ConcreteSpec.WorkM.reverse rows
  if rows.isEmpty then ConcreteSpec.WorkM.pure rows else backwards

def matchDropped {γ : Type} (rows : List γ) (first : Option γ) : ConcreteSpec.WorkM (List γ) :=
  let backwards := ConcreteSpec.WorkM.reverse rows
  match first with
  | none => ConcreteSpec.WorkM.pure rows
  | some _ => backwards

/-- A parameter dropped on one branch: its argument was computed by the caller. -/
def chooseAction {γ : Type} (rows : List γ) (action : ConcreteSpec.WorkM (List γ)) :
    ConcreteSpec.WorkM (List γ) :=
  if rows.isEmpty then ConcreteSpec.WorkM.pure rows else action

def parameterDropped {γ : Type} (rows : List γ) : ConcreteSpec.WorkM (List γ) :=
  chooseAction rows (ConcreteSpec.WorkM.reverse rows)

-- Native-backed case analysis.

def arrayCases {γ : Type} (rows : Array γ) : List γ := match rows with | ⟨xs⟩ => xs

def stringCases (text : String) : ByteArray := match text with | ⟨bytes, _⟩ => bytes

/-- A held action in the operand of an instance tree, whose selected field is all that is scanned. -/
class Held {γ : Type} (action : ConcreteSpec.WorkM (List γ)) where
  value : ConcreteSpec.WorkM (List γ)

@[instance_reducible] instance heldOf {γ : Type} (action : ConcreteSpec.WorkM (List γ)) :
    Held action := ⟨action⟩

def instanceAction {γ : Type} (rows : List γ) : ConcreteSpec.WorkM (List γ) :=
  @Held.value _ (ConcreteSpec.WorkM.reverse rows) (heldOf (ConcreteSpec.WorkM.reverse rows))

/-- A dictionary whose compiled code reverses the rows it captured, behind an instance whose
kernel value is a constant tree. -/
class Choice {γ : Type} (rows : List γ) where
  choose : Nat → Nat
  tag : Nat

@[instance_reducible] def reversingChoice {γ : Type} (rows : List γ) : Choice rows :=
  ⟨fun n => if rows.reverse.isEmpty then n else n + 1, 0⟩

@[implemented_by reversingChoice] instance plainChoice {γ : Type} (rows : List γ) : Choice rows :=
  ⟨id, 0⟩

def replacedInstance {γ : Type} (rows : List γ) : Nat := @Choice.choose _ rows (plainChoice rows) 0

/-- A constant the audit accepts without scanning (`probeValue`), whose compiled code the compiler
replaces (`@[csimp]`) with a traversal. -/
def replacedLeaf (n : Nat) : Nat := n

def replacedLeafImpl (n : Nat) : Nat := (List.replicate n ()).length

@[csimp] theorem replacedLeaf_eq : @replacedLeaf = @replacedLeafImpl := by
  funext n
  simp [replacedLeaf, replacedLeafImpl]

def replacedLeafUse (n : Nat) : Nat := replacedLeaf n

end

end Probe

private def listedIn (groups : List (String × List Name)) (name : Name) : Bool :=
  groups.any fun (_, names) => names.contains name

private def collections : List Name := [`List, `Array, `ConcreteSpec.Core.AList]

private def checkM : Name := `Concrete.Memory.SSARenamingCheck.CheckM

private def checkInternals : List Name :=
  [checkM ++ `mk, checkM ++ `step, checkM ++ `rec, checkM ++ `casesOn, checkM ++ `recOn]

/-- Notation elaborates to operations and instance dictionaries, which the
audit checks using their Lean declaration names. -/
private def denied (name : Name) : Bool :=
  let name := privateToUserName name
  name == `Concrete.Memory.SSARenamingCheck.WorkPlan.spec ||
  name == `ConcreteSpec.WorkM.result ||
  name == `ConcreteSpec.WorkM.cost ||
  name == `ConcreteSpec.WorkM.account ||
  name == `ConcreteSpec.WorkM.finish ||
  [`ConcreteSpec.WorkM.casesOn, `ConcreteSpec.WorkM.rec,
   `ConcreteSpec.WorkM.recOn].contains name ||
  name == `ConcreteSpec.NameTrie.key ||
  [`ConcreteSpec.NameTrie.lookup, `ConcreteSpec.NameTrie.insert,
   `ConcreteSpec.NameTrie.indexDeclarations].contains name ||
  name == `ConcreteSpec.IndexedContext.snapshot ||
  name == `ConcreteSpec.IndexedContext.lookupWithWork ||
  name == `Concrete.Memory.SSARenamingCheck.DistinctKey.path ||
  name == `Concrete.Memory.SSARenamingCheck.PathCodec.prepend ||
  name == `Concrete.Memory.SSARenaming.ProgramRenaming.witnessOf ||
  -- The SSA budget is private to `CheckM`: its constructor, state-passing field and
  -- eliminators read, replace or fork the remaining budget. Only the reviewed operations in
  -- `Work` use them. `CheckM.run` is checked by its caller in `traversals`.
  checkInternals.contains name ||
  [`List.sum, `List.isPerm, `Nat.fold, `Nat.decEq, `Nat.beq, `Int.decEq, `String.beq, `String.decEq,
   `Substring.Raw.beq, `Lean.Name.beq, `ByteArray.decEq, `ByteArray.beq].contains name ||
  collections.any fun ns =>
    [`find?, `findSome?, `lookup, `filter, `filterMap, `filterMapM, `map, `mapM, `flatMap,
     `foldl, `foldr, `foldlM, `foldrM, `any, `all, `elem, `contains, `erase, `eraseAll,
     `insert, `update, `append, `length, `eraseDups, `eraseDupsBy, `nodupDecidable,
     `decidableMem, `decEq, `beq, `reverse, `reverseAux, `drop, `take, `zip, `zipWith, `zipIdx, `flatten, `join,
     `get, `get?, `getD, `getElem, `getElem?, `getLast, `getLast?, `forIn, `forIn', `isPrefixOf, `decEqAux,
     `hasDecEq, `attach, `attachWith, `toList, `toArray, `concat, `eraseIdx, `set, `modify,
     `splitAt, `partition, `takeWhile, `dropWhile, `idxOf, `findIdx, `count, `countP, `scanl, `scanr,
     `get!, `extract, `dropLast, `takeLast, `getLastD, `findIdx?, `findIdxM?, `isSuffixOf,
     `isSuffixOf?, `isPrefixOf?, `lex, `compareLex, `setIfInBounds, `modifyM, `mapIdx, `mapIdxM, `replicate, `range, `range', `merge, `mergeSort, `insertionSort].any fun op =>
      let operation := ns ++ op
      let tailRecursive := ns.str (op.toString ++ "TR")
      (operation.isPrefixOf name || tailRecursive.isPrefixOf name) &&
        !(name.components.drop operation.components.length).any
          (fun part => part.toString.startsWith "match_")

/-- Structural recursion elaborates to a recursive inductive's eliminator.
Well-founded recursion has a separate kernel entry point. -/
private def recursiveEliminator (env : Environment) (name : Name) : Bool :=
  name == `WellFounded.fix ||
  ((name.toString.splitOn "." |>.getLast!).startsWith "brecOn" || name.toString.endsWith ".recOn") &&
    (match env.find? name.getPrefix with
    | some (.inductInfo info) => info.isRec
    | _ => false) ||
  match env.find? name with
  | some (.recInfo info) =>
    info.all.any fun family =>
      match env.find? family with
      | some (.inductInfo familyInfo) => familyInfo.isRec
      | _ => false
  | _ => false

private def equalityDictionary (env : Environment) (name : Name) : Bool :=
  match env.find? name with
  | none => false
  | some info =>
    let type := info.type.getForallBody
    (type.isAppOf `DecidableEq || type.isAppOf `BEq) &&
      match type.getAppArgs[0]?.bind (·.getAppFn.constName?) with
      | some family =>
        match env.find? family with
        | some (.inductInfo info) => info.isRec && family != `Nat
        | _ => false
      | none => false

/-- The parameters of reviewed operations and constructors that hold a specification function:
the reviewed operation mentions it only in types or stores it unevaluated, and every constructor
field listed here has a denied projection, so no audited code calls it. The audit accepts the
argument at such a position unscanned only when it is delayed by construction (`delayedArgument`):
a literal lambda, or a constant applied to fewer arguments than its definition binds, whose
operands are scanned. Any other argument is computed where it is passed, and is scanned. A
higher-order primitive's executable callback is scanned. -/
private def specificationArgument (name : Name) (binder : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  (privateToUserName name == `ConcreteSpec.Admission.packBatch && binder == `program) ||
  ([`ConcreteSpec.Admission.dischargeRow, `ConcreteSpec.Admission.rowFromConditions].contains
    (privateToUserName name) && binder == `language) ||
  (name == ns ++ `WorkPlan.mk && binder == `spec) ||
    ((name == ns ++ `requireSome || name == ns ++ `WorkPlan.observe) && binder == `expected) ||
    (privateToUserName name == ns ++ `checkProgram && binder == `witness) ||
    (name == `Concrete.Memory.SSARenaming.ProgramRenaming.mk && binder == `witnessOf) ||
    (name == ns ++ `matchAllWith && binder == `eligible) ||
    ([`WorkPlan.findWith, `WorkPlan.arrayFind, `meteredArrayFind, `meteredFindWith].any
      (fun op => name == ns ++ op) && binder == `accepts) ||
    (name == ns ++ `DistinctKey.mk && binder == `path) ||
    (privateToUserName name == ns ++ `PathCodec.mk && binder == `prepend) ||
    (privateToUserName name == ns ++ `listKeyM && binder == `encode) ||
    -- `measured` reads neither: they only pin its result, and compiled code calls
    -- `measured._redArg` with the check and the budget alone.
    (name == ns ++ `measured && (binder == `units || binder == `value)) ||
    ([ `meteredMap, `meteredFilter, `meteredFilterMapWith, `meteredFilterMapOption,
       `meteredFlatMap, `meteredAll, `meteredAny, `requireEach, `meteredFoldr, `meteredFoldl].any (fun op => name == ns ++ op) &&
      (binder == `f || binder == `p))

/-- Whether the compiler drops the parameter `binder` of `callee` at a call supplying `supplied`
arguments: the call is saturated, and the compiled `callee` is a non-recursive declaration the
compiler inlines at every saturated call (`@[inline]`; the arity reduction pass marks its wrapper
so) whose code never reads the parameter. The inlined argument is then a dead binding and is never
computed. This holds for the wrapper the arity reduction pass leaves (one call of
`callee._redArg` that does not pass the parameter) and for that wrapper once the compiler has
inlined `callee._redArg` into it. A partial application builds a closure of the wrapper, which
evaluates the argument, so it does not qualify. -/
private def compiledUnused (callee binder : Name) (supplied : Nat) : CoreM Bool := do
  let some decl ← Compiler.LCNF.getMonoDecl? callee | return false
  unless supplied ≥ decl.params.size && decl.inlineAttr && !decl.recursive do return false
  let .code code := decl.value | return false
  let some param := decl.params.find? (·.binderName == binder) | return false
  return !code.collectUsed.contains param.fvarId

/-- The operands an argument at a specification position (`specificationArgument`) evaluates when
it is delayed by construction: none for a literal lambda, whose body runs only when called, or for
a local, and
the arguments of a constant applied to fewer arguments than its definition or constructor binds,
which build a closure without running the constant. Anything else (`none`) is a computed value
and is scanned. At a constructor, the field's projection must be denied, so that no audited code
calls the stored function. -/
private def delayedArgument (callee binder : Name) (arg : Expr) : MetaM (Option (List Expr)) := do
  let env ← getEnv
  if let some (.ctorInfo ctor) := env.find? callee then
    let some field := getProjFnForField? env ctor.induct binder | return none
    unless denied field do return none
  let arg := arg.consumeMData
  -- A local is a value already: a parameter, or a `let` scanned where it is bound (a closure's
  -- body runs only when called).
  if arg.isLambda || arg.isFVar then return some []
  let some head := arg.getAppFn.consumeMData.constName? | return none
  let arity := match env.find? head with
    | some (.defnInfo info) => info.value.getNumHeadLambdas
    | some (.ctorInfo info) => info.numParams + info.numFields
    | _ => 0
  let args := arg.getAppArgs
  return if args.size < arity then some args.toList else none

/-- Equality transport compiles to its transported value. -/
private def transportValue (name : Name) : Option (Nat × Nat) :=
  if name == `Eq.rec || name == `Eq.ndrec then some (3, 6)
  else if name == `Eq.recOn || name == `Eq.casesOn then some (5, 6)
  else if name == `Eq.mp || name == `Eq.mpr then some (3, 4)
  else none

private def workModule := `Concrete.Memory.SSARenamingCheck.Work

/-- Exact entry points of the primitives that reserve traversal, comparison
or encoding work. The call scanner still visits executable arguments. -/
private def reviewedPrimitive (env : Environment) (name : Name) : Bool :=
  let owner := (env.getModuleIdxFor? name).bind (fun i => env.header.moduleNames[i.toNat]?)
  let ns := `Concrete.Memory.SSARenamingCheck
  (owner == some workModule &&
    [`CheckM.instMonad, `CheckM.pure, `CheckM.bind, `tick, `reject, `require, `requireEach, `chargeRows, `chargeCount, `chargeNat,
     `meteredNameChars, `meteredEq, `meteredBEq, `requireEq, `eachRow, `requireEmpty,
     `reverseRows, `prependReversed, `meteredDisjoint, `meteredLookup, `meteredErase,
     `meteredArrayFind, `meteredArrayRows, `requireSome, `checkDistinctSmall,
     `requireListEqual, `requireColumnsEqual, `requireRowEqual, `meteredAny, `meteredAll,
     `meteredAppend, `meteredContains, `meteredFilter, `meteredEraseFirst, `meteredMap,
     `mapRows, `meteredSucc, `meteredParams, `matchAllWith, `meteredArgsRows, `dropRows,
     `stripPrefix, `meteredFilterMapWith, `meteredFilterMap, `meteredFlatMap,
     `meteredOpDefs, `meteredLength, `meteredGet, `meteredFindWith, `attachRows,
     `meteredListEq, `meteredZipIdx, `meteredFilterMapOption, `requireAbsent,
     `meteredDedup, `meteredDedupFacts, `meteredFoldr, `meteredFoldl, `measured,
     `WorkPlan.all, `WorkPlan.any, `WorkPlan.arrayFind, `WorkPlan.disjoint, `WorkPlan.equal,
     `WorkPlan.findWith, `WorkPlan.get, `WorkPlan.instMonad, `WorkPlan.length,
     `WorkPlan.listEq, `WorkPlan.map, `WorkPlan.observe, `WorkPlan.reserve, `WorkPlan.zipIdx,
     `instEqualityWorkOption, `instEqualityWorkProd, `instEqualityWorkSigma,
     `instEqualityWorkNat, `instEqualityWorkBlockId, `instEqualityWorkBool,
     `instEqualityWorkCFGSite, `instEqualityWorkDeclId, `instEqualityWorkEarlyTy,
     `instEqualityWorkFieldId, `instEqualityWorkFnId, `instEqualityWorkName,
     `instEqualityWorkOccurrence, `instEqualityWorkOrigin, `instEqualityWorkPlace,
     `instEqualityWorkPlaceId, `instEqualityWorkSSAReadLiteral, `instEqualityWorkSSAValue,
     `instEqualityWorkSTy, `instEqualityWorkList, `instEqualityWorkOperationCheck
    ].any (fun op => name == ns ++ op)) ||
  (owner == some `ConcreteSpec.Spec.Work &&
    [`ConcreteSpec.WorkM.instMonad, `ConcreteSpec.WorkM.bind,
     `ConcreteSpec.WorkM.attach, `ConcreteSpec.WorkM.loop].contains name) ||
  (owner == some (ns ++ `KeyIndex) &&
    [`BlockIndex.build, `BlockIndex.find, `KeyBuckets.build, `KeyBuckets.find,
     `KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `KeySet.build, `KeySet.contains,
     `KeySet.insert, `KeySet.requireMember, `checkDistinctIndexed, `dedupIndexed,
     `instDistinctKeyBindingNode, `instDistinctKeyBlockId, `instDistinctKeyFnId,
     `instDistinctKeyNat, `instDistinctKeyOccurrence, `instDistinctKeyOrigin,
     `instDistinctKeyPlaceId, `KeyMap.find, `KeyMap.insert
    ].any (fun op => name == ns ++ op)) ||
  (owner == some `ConcreteSpec.Spec.Slice1Context &&
    privateToUserName name == `ConcreteSpec.PackedVars.keyAt) ||
  (owner == some `ConcreteSpec.Admission.Early &&
    privateToUserName name == `ConcreteSpec.Admission.coreTableAt) ||
  (owner == some `ConcreteSpec.Spec.NameTrie &&
    [`ConcreteSpec.NameTrie.encode, `ConcreteSpec.NameTrie.lookupName,
     `ConcreteSpec.NameTrie.insertName].contains name)

private def metersEquality (env : Environment) (name : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  reviewedPrimitive env name ||
    ([`KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `TrieIndex.buildWith,
      `checkDistinctIndexed, `KeySet.build, `KeySet.insert, `KeySet.requireMember,
      `reach, `reachUsing, `flood].any fun op => privateToUserName name == ns ++ op)

private def workMonad (monad : Expr) : Bool :=
  monad.isConstOf `ConcreteSpec.WorkM ||
    (monad.isAppOf `ExceptT && (monad.getAppArgs[1]?.bind Expr.constName?) == some `ConcreteSpec.WorkM)

/-- A budgeted monad, possibly behind a reducible alias: specification `WorkM`, the SSA checker's
`CheckM`, or a state monad `StateT σ m` for any state. Its bind, pure and map are inspected as
written, because unfolding the implementation would erase a discarded computation. -/
private def budgetedMonad (monad : Expr) : MetaM Bool := do
  let monad ← withReducible (whnf monad)
  return workMonad monad || monad.isConstOf checkM || monad.isAppOfArity `StateT 2

/-- Whether `type` is a state-passing computation `StateT σ m α`, for any state type `σ` and
monad `m`. Applying such a value to a state runs it from that state. `CheckM` is not one: its
state-passing field is private to `Work`, and no bare function converts to it. -/
private def statePassing (type : Expr) : MetaM Bool := do
  return (← withReducible (whnf type)).isAppOfArity `StateT 3

/-- Whether `value`, expected at `type`, builds a state-passing computation by hand: `type` is
`StateT σ m α` for any `σ` and `m`, possibly after parameters that `value` binds, and `value`
binds the state itself. -/
private partial def forgesState (type value : Expr) : MetaM Bool := do
  let type ← withReducible (whnf type)
  if type.isAppOfArity `StateT 3 then return value.consumeMData.isLambda
  match type, value.consumeMData with
  | .forallE name domain body info, .lam _ _ inner _ =>
    withLocalDecl name info domain fun arg =>
      forgesState (body.instantiate1 arg) (inner.instantiate1 arg)
  | _, _ => return false

/-- A budgeted action whose result a `let` may discard: a `WorkM` computation, a `CheckM` check
or a state-passing computation. -/
private def budgetedAction (type : Expr) : MetaM Bool := do
  -- `StateT` is a definition, so the state-passing test sees the type before `whnf` unfolds it.
  if ← statePassing type then return true
  let type ← whnf type
  return type.isAppOf `ConcreteSpec.WorkM || type.isAppOf checkM

/-- A configuration value mentions no local other than the compiled slice, a fixed identifier:
it is a program constant for the compiler configuration, independent of the carrier. Its
projection is scanned through the field it selects; the projection of any other operand also
scans the operand, whose other fields are evaluated as well. -/
private def configurationValue (term : Expr) : MetaM Bool := do
  if term.hasMVar || term.hasLooseBVars then return false
  (collectFVars {} term).fvarIds.allM fun id => do
    return (← withReducible (whnf (← id.getType))).isConstOf `ConcreteSpec.Core.SliceId

/-- The modules outside the project: the Lean toolchain and the pinned backend dependency. Every
constant they declare that a root reaches must be on one of the reviewed lists below. Constants
declared in the project, or in the file under audit (the harness, its probes and fixtures), are
scanned. -/
private def foreignRoots : List Name := [`Init, `Std, `Lean, `Lake, `LeanCompilerBackend]

private def foreign (env : Environment) (name : Name) : Bool :=
  match (env.getModuleIdxFor? name).bind (fun i => env.header.moduleNames[i.toNat]?) with
  | some owner => foreignRoots.contains owner.getRoot
  | none => false

/-- Whether the compiler runs something other than the kernel value of `name`: an
`implemented_by` target or an `@[extern]` primitive. -/
private def runtimeReplaced (env : Environment) (name : Name) : Bool :=
  (Compiler.getImplementedBy? env name).isSome || isExtern env name

/-- Whether the compiler substitutes another constant for `name` (`@[csimp]`). A scanned
definition reaches its replacement (`dependencies`); a constant the audit does not scan, and a
budget wrapper, must not have one, since the code that runs would not be the code reviewed.
The trust ban refuses every `@[csimp]` theorem in the project outside a reviewed list. -/
private def csimpReplaced (env : Environment) (name : Name) : Bool :=
  ((Compiler.CSimp.ext.getState env).map.find? name).isSome

/-- The toolchain's `@[csimp]` replacements of per-site allowances (`boundedDependency`), each a
tail-recursive implementation that does the same work per element of the same list: the
allowance's bound on that list (two binding events per prefix, one optional destination or read)
holds for the code that runs. -/
private def allowanceReplacement : List (Name × Name) :=
  [(``List.append, ``List.appendTR), (``List.flatMap, ``List.flatMapTR)]

/-- Whether the compiler replaces `name` (`@[csimp]`) by anything other than its reviewed
replacement (`allowanceReplacement`). -/
private def unreviewedReplacement (env : Environment) (name : Name) : Bool :=
  match (Compiler.CSimp.ext.getState env).map.find? name with
  | none => false
  | some entry => !allowanceReplacement.contains (name, entry.toDeclName)

/-- An inductive type whose runtime representation is not its constructors: a constructor or a
structure projection is natively implemented (`Array`, `ByteArray`, `String`, `FloatArray`,
`Task`, `Thunk`, the fixed-width integers). Its case analysis and projections compile to the
native conversion (such as `Array.toList`, a copy of the whole array), so its recursor,
`casesOn`, projection functions and primitive projections are unclassified. No production root
reaches one. -/
private def nativeBacked (env : Environment) (type : Name) : Bool :=
  match env.find? type with
  | some (.inductInfo info) =>
    info.ctors.any (runtimeReplaced env) ||
      ((getStructureInfo? env type).map fun info => info.fieldNames.any fun field =>
        (getProjFnForField? env type field).any (runtimeReplaced env)).getD false
  | _ => false

/-- Toolchain primitives the compiler implements natively, so their logical definition is not
what runs and is not scanned. Each group says why its cost is bounded where the audit allows it.
Budgeting the width of Nat and Int operands is a separate obligation from bounding traversal. -/
private def toolchainPrimitives : List (String × List Name) := [
  ("Nat arithmetic and comparison on runtime integer limbs, not their unary recursion",
    [`Nat.ble, `Nat.add, `Nat.sub, `Nat.log2, `Nat.decLe, `Nat.decLt]),
  ("Int arithmetic, comparison and boxing on runtime integer limbs, not their case analysis",
    [`Int.add, `Int.sub, `Int.neg, `Int.natAbs, `Int.decLe, `Int.ofNat, `Int.negSucc]),
  ("the size field of an array header and the byte length a string stores",
    [`Array.size, `String.utf8ByteSize])]

/-- Toolchain definitions whose kernel value is the code that runs (they are safe, with no
`implemented_by` or `@[extern]`, which `classify` checks). They are scanned like project code,
so everything they reach is classified in turn; the list only admits them into the closed world.
-/
private def scannedToolchain : List (String × List Name) := [
  ("constant-time Boolean connectives, decisions and branches",
    [`Bool.and, `Bool.or, `Bool.not, `Bool.Internal.and, `Bool.Internal.or, `Bool.Internal.not,
     `Bool.beq, `Bool.decEq, `bne, `instDecidableEqBool, `instDecidableAnd, `instDecidableNot,
     `decidable_of_iff, `decidable_of_decidable_of_iff, `Decidable.isTrue, `Decidable.isFalse,
     `ite, `dite, `cond, `False.elim]),
  ("function and unit plumbing, and the identity monad",
    [`id, `inferInstance, `Function.comp, `Function.const, `Unit.unit, `Id.run, `Id.instMonad]),
  ("equality dictionaries that name a toolchain decision procedure, which is classified in turn
    (`Nat.decEq`, `Int.decEq` and `String.decEq` are reported unless paid for at the call)",
    [`instDecidableEqNat, `Int.instDecidableEq, `instDecidableEqString]),
  ("one case analysis of an option, and the option dictionaries built from those operations",
    [`Option.any, `Option.bind, `Option.getD, `Option.isSome, `Option.map, `Option.orElse,
     `Option.toList, `Option.decidableEqNone, `Option.instBEq, `Option.instBEq.beq,
     `Option.instDecidableEq, `instMonadOption, `instAlternativeOption, `instFunctorOption]),
  ("one case analysis of an exception or option result per bind, catch or lift; the base monad's
    operations are scanned at the call",
    [`Except.map, `Except.mapError, `Except.bind, `Except.pure, `Except.instMonad,
     `ExceptT.bind, `ExceptT.bindCont, `ExceptT.instMonad,
     `ExceptT.instMonadLift, `ExceptT.lift, `ExceptT.map, `ExceptT.mk, `ExceptT.pure,
     `ExceptT.run, `ExceptT.tryCatch, `OptionT.bind, `OptionT.fail, `OptionT.instAlternative,
     `OptionT.instMonad, `OptionT.lift, `OptionT.mk, `OptionT.orElse, `OptionT.pure,
     `OptionT.run, `instMonadExceptOfExceptTOfMonad, `instMonadExceptOfMonadExceptOf,
     `instMonadLiftT, `instMonadLiftTOfMonadLift, `throwThe, `tryCatchThe, `liftM]),
  ("the first cell of a list only",
    [`List.head?, `List.tail, `List.isEmpty]),
  ("dictionaries whose fields are the operations they name; a dictionary is scanned at the
    function holding it, where those operations are classified (`List.append` and the `while`
    and `repeat` loop `Lean.Loop.forIn` are reported)",
    [`List.instAppend, `instHAppendOfAppend, `Lean.instForInLoopUnitOfMonad, `instAddNat,
     `instHAdd, `instSubNat, `instHSub, `instMulNat, `instHMul,
     `Nat.instDiv, `instHDiv, `Nat.instMod, `instHMod, `Int.instAdd, `instNatCastInt, `Nat.cast,
     `instOfNatNat, `Zero.ofOfNat0, `instLENat, `instMinNat, `minOfLe, `instBEqOfDecidableEq])]

/-- Values that stand for an arbitrary action, or for a reviewed leaf, in the planted controls.
They exist only in this file, which no production module imports, and are never compiled into a
checker. -/
private def probeValue (name : Name) : Bool :=
  [`SSAMetering.Probe.opaqueAction, `SSAMetering.Probe.opaqueStep,
   `SSAMetering.Probe.replacedLeaf].contains name

/-- How the audit accounts for a reached constant. -/
private inductive Classification where
  /-- Its kernel value is the code that runs; the value is scanned. -/
  | scanned
  /-- Reviewed or structural: constant work at the call, whose operands the caller scans. -/
  | leaf
  /-- Outside the closed world: a finding. -/
  | unclassified
  deriving BEq

/-- The closed world. Every constant a root reaches is one of:
- a reviewed metered primitive of the project (`reviewedPrimitive`) or a toolchain primitive
  (`toolchainPrimitives`), whose cost is reviewed and whose value is not scanned;
- a constructor without a native implementation (one allocation), a type former (erased), or the
  recursor of a non-recursive inductive (one case analysis; recursive ones are reported above);
- a safe definition without a native implementation that the project or the file under audit
  declares, a match or no-confusion auxiliary, a projection function, or a listed toolchain
  definition (`scannedToolchain`): its value is scanned.
Anything else is unclassified, and reported: axioms, `opaque` constants (including every `partial
def` and the loops of `while` and `repeat`), unsafe definitions, natively implemented constants
not listed, quotient primitives, and every toolchain definition not on a list. -/
private def classify (env : Environment) (name : Name) : MetaM Classification := do
  if reviewedPrimitive env name || listedIn toolchainPrimitives name || probeValue name then
    return if csimpReplaced env name then .unclassified else .leaf
  match env.find? name with
  | some (.ctorInfo _) =>
    return if runtimeReplaced env name || csimpReplaced env name then .unclassified else .leaf
  | some (.recInfo info) =>
    return if nativeBacked env info.getMajorInduct || csimpReplaced env name then .unclassified
      else .leaf
  | some (.inductInfo _) => return .leaf
  | some (.defnInfo info) =>
    if ← isTypeFormerType info.type then return .leaf
    if info.safety != .safe || runtimeReplaced env name then return .unclassified
    if let some projection := env.getProjectionFnInfo? name then
      if let some (.ctorInfo ctor) := env.find? projection.ctorName then
        if nativeBacked env ctor.induct then return .unclassified
    if !foreign env name || isMatcherCore env name || isNoConfusion env name ||
        (env.getProjectionFnInfo? name).isSome || listedIn scannedToolchain name then
      return .scanned
    return .unclassified
  | _ => return .unclassified

/-- A name literal: `Name.anonymous`, or `Name.str`/`Name.mkStrN` applied to a name literal and
string literals. It is a closed term, which the compiler hoists to a module constant built once,
so its construction (and the hash `Name.str` caches) is independent of the input. Any other
name construction reaches `Name.str` or `Name.mkStrN` and is classified as usual. -/
private partial def nameLiteral (term : Expr) : Bool :=
  let term := term.consumeMData
  let stringLiteral (arg : Expr) := match arg.consumeMData with
    | .lit (.strVal _) => true
    | _ => false
  term.isConstOf `Lean.Name.anonymous ||
    (term.isAppOfArity `Lean.Name.str 2 && nameLiteral term.appFn!.appArg! &&
      stringLiteral term.appArg!) ||
    ([`Lean.Name.mkStr1, `Lean.Name.mkStr2, `Lean.Name.mkStr3, `Lean.Name.mkStr4,
      `Lean.Name.mkStr5, `Lean.Name.mkStr6, `Lean.Name.mkStr7, `Lean.Name.mkStr8].any
        (term.isAppOf ·) && term.getAppArgs.all stringLiteral)

/-- A numeral: a raw natural literal or `OfNat.ofNat` of one. -/
private def numeral (term : Expr) : Bool :=
  match term.consumeMData with
  | .lit (.natVal _) => true
  | term => term.isAppOfArity ``OfNat.ofNat 3 && match term.appFn!.appArg!.consumeMData with
    | .lit (.natVal _) => true
    | _ => false

/-- An empty array allocated with a numeral capacity: a fixed allocation, independent of the
input. The same allocators with any other capacity are natively implemented and unclassified. -/
private def fixedAllocation (term : Expr) : Bool :=
  (term.isAppOfArity ``Array.mkEmpty 2 || term.isAppOfArity ``Array.emptyWithCapacity 2) &&
    numeral term.appArg!

/-- Equality dictionaries whose decision procedure a metered equality operation pays for: the
operation charges the `EqualityWork` instance of the same type, which reserves every field the
procedure compares, before it decides. Each group names the `EqualityWork` instance that pays. -/
private def paidEqualityInstances : List (String × List Name) := [
  ("toolchain structural equality on Nat, Bool and UInt8 (EqualityWork Nat charges the bit width;
    Bool and UInt8 are fixed width)",
    [`instDecidableEqNat, `instDecidableEqBool, `instDecidableEqUInt8]),
  ("toolchain equality of lists, options, pairs and dependent pairs, which decides through the
    element dictionaries (EqualityWork List ticks per row; Option, Prod and Sigma charge each
    component)",
    [`instDecidableEqList, `Option.instDecidableEq, `instDecidableEqProd, `instDecidableEqSigma]),
  ("Boolean equality from a decision procedure, and of options through the element's equality",
    [`instBEqOfDecidableEq, `Option.instBEq]),
  ("derived equality of identifiers (EqualityWork FnId, DeclId, FieldId, BlockId, PlaceId and
    Name charge every name byte and the bit width of every number)",
    [`ConcreteSpec.Core.instDecidableEqFnId, `ConcreteSpec.Core.instDecidableEqDeclId,
     `ConcreteSpec.Core.instDecidableEqFieldId, `ConcreteSpec.Core.instDecidableEqBlockId,
     `ConcreteSpec.Core.instDecidableEqPlaceId, `ConcreteSpec.instDecidableEqName]),
  ("derived equality of sites, origins and checker rows (EqualityWork Occurrence, CFGSite, Origin,
    Operator, OperationCheck, BindingNode and AddKind charge every field)",
    [`Concrete.Interfaces.instDecidableEqOccurrence, `Concrete.Interfaces.instDecidableEqCFGSite,
     `ConcreteSpec.StageInterface.instDecidableEqOrigin,
     `ConcreteSpec.StageInterface.instDecidableEqOperator,
     `Concrete.Interfaces.instDecidableEqOperationCheck,
     `Concrete.Memory.SSARenamingCheck.instDecidableEqBindingNode,
     `Concrete.Memory.SSAStaticCheck.instDecidableEqAddKind]),
  ("derived equality of types, places and reads (EqualityWork EarlyTy, STy, Place and SSARead
    charge every identifier they contain)",
    [`ConcreteSpec.StageInterface.instDecidableEqEarlyTy, `ConcreteSpec.instDecidableEqSTy,
     `Concrete.Memory.SSARenamingCheck.instDecidableEqPlaceEarlyTy,
     `Concrete.Memory.SSARenamingCheck.instDecidableEqSSAReadEarlyTyLiteralLang])]

/-- The dictionary at a `DecidableEq` or `BEq` parameter of a metered equality operation is paid
for when it is a tree of the reviewed instances above (possibly eta-expanded): each instance
argument is again such a tree or an instance parameter of the enclosing function (whose callers
supply it at a checked call). The tree's other arguments, such as type indices, are evaluated at
the call, and are returned to be scanned. Any other dictionary, such as a lambda deciding by
itself or an application of an unreviewed function, is not paid for (`none`) and is scanned like
any argument. -/
private partial def paidEqualityDictionary (term : Expr) : MetaM (Option (List Expr)) := do
  match term.consumeMData.eta with
  | .fvar id =>
    return if (← id.getDecl).binderInfo.isInstImplicit then some [] else none
  | term =>
    let some head := term.getAppFn.constName? | return none
    unless listedIn paidEqualityInstances (privateToUserName head) do return none
    let args := term.getAppArgs
    forallBoundedTelescope (← inferType term.getAppFn) args.size fun params _ => do
      let mut values := []
      for (arg, param) in args.zip params do
        if (← isProof arg) || (← isType arg) then continue
        if (← param.fvarId!.getDecl).binderInfo.isInstImplicit then
          let some more ← paidEqualityDictionary arg | return none
          values := more ++ values
        else
          values := arg :: values
      return some values

/-- A tree of instances at a projection that unfolds: an instance parameter of the enclosing
function, or an instance constant whose definition is a constant or constructor application with
no `let` (so the unfolding drops no evaluation), applied to types, proofs, such trees and other
operands. The projection's unfolding is exactly the code of the selected field, which is scanned
at the call; building the tree evaluates only its operands, which are returned to be scanned. -/
private partial def instanceTree (term : Expr) : MetaM (Option (List Expr)) := do
  if (← isProof term) || (← isType term) || (← isTypeFormer term) then return some []
  match term.consumeMData with
  | .fvar id => return if (← id.getDecl).binderInfo.isInstImplicit then some [] else none
  | term =>
    let env ← getEnv
    let some head := term.getAppFn.constName? | return none
    let some (.defnInfo info) := env.find? head | return none
    -- The instance's value must be the code that runs: safe, and not `implemented_by`,
    -- `@[extern]` or `@[csimp]`. Only its selected field runs, and that field is classified.
    unless isInstanceCore env head && info.safety == .safe && !runtimeReplaced env head &&
        !csimpReplaced env head do return none
    let direct ← lambdaTelescope info.value fun _ body => do
      return body.getAppFn.isConst && (body.find? (· matches .letE ..)).isNone
    unless direct do return none
    let args := term.getAppArgs
    forallBoundedTelescope info.type args.size fun params _ => do
      let mut operands := []
      for (arg, param) in args.zip params do
        if (← param.fvarId!.getDecl).binderInfo.isInstImplicit then
          let some more ← instanceTree arg | return none
          operands := more ++ operands
        else
          operands := arg :: operands
      return some operands

/-- A specification `WorkM` action, possibly behind a reducible alias. Unlike a `CheckM` check,
which is a closure, it is computed where it is built, cost included. -/
private def specificationAction (type : Expr) : MetaM Bool := do
  return (← whnf type).isAppOf `ConcreteSpec.WorkM

/-- A budgeted action held as a value: a specification `WorkM` action, which is strict, so its work
is done where it is built, or a `CheckM` check, which held as data leaves the monadic sequence the
audit follows from its construction to its run. -/
private def heldAction (type : Expr) : MetaM Bool := do
  let type ← whnf type
  return type.isAppOf `ConcreteSpec.WorkM || type.isAppOf checkM

/-- Toolchain operations that run or select the budgeted action they are passed rather than hold
it: the monad operations of a bind, map, sequence, lift or run (whose action reaches the running
total, or is scanned at its own call), and the branches of a conditional, of which only the selected
one is computed. -/
private def actionRunners : List Name :=
  [``Bind.bind, ``Functor.map, ``SeqLeft.seqLeft, ``SeqRight.seqRight, ``Seq.seq, ``liftM,
   ``ExceptT.run, ``ExceptT.mk, ``ExceptT.lift, ``OptionT.run, ``OptionT.mk, ``OptionT.lift,
   ``ite, ``dite, ``cond]

/-- How a callee's own type declares the parameter that receives a budgeted action: as a `WorkM`
or `CheckM` action, as an application of one of the callee's own type-constructor parameters (the
monad a monad-generic operation runs, such as `matchAllWith`'s `visit : M Unit`), or as anything
else (a type variable or a container). -/
private inductive DeclaredParameter where
  | action
  | ownMonad
  | data

/-- Whether passing a budgeted action to `fn` holds it as data. `declared` says how the parameter
receiving it is declared in the callee's own type (`DeclaredParameter`). The
callee is followed through the values of `let`-bound locals, so `let cons := @List.cons _; cons
action []` is the constructor. A constructor holds its fields, including when partially applied
(`WorkPlan.mk` holds the check it runs from its own bind, and is the one reviewed holder). A
runner (`actionRunners`), a matcher or structural recursion (whose alternatives are scanned at
the instantiated type) and a parameter (whose argument is scanned where it is supplied) do not
hold it. A lambda applied in place, such as the class field a projection unfolds to, holds it
unless its binder is declared as an action, since its body is scanned under that binder's type.
Any other constant holds it at a parameter declared as data, whether it is a project
definition, a reviewed primitive or a toolchain function: there the parameter has a type variable
or a container type, so the callee's own scan sees no action, and a strict specification action is
computed without its cost reaching the running total (`WorkM.pure`, `CheckM.pure`, the `pure` of a
`WorkPlan`, a generic pair or singleton helper). At a parameter typed by the callee's own monad
parameter, only a reviewed primitive runs it (by review); the scan of any other definition sees
no action there, so it holds it. At a parameter declared as an action, a project definition or
reviewed primitive consumes it (its own scan, or its review, follows it), and a toolchain
function returns or drops it unscanned. -/
private partial def holdsAction (env : Environment) (fn : Expr) (binder : Name)
    (declared : DeclaredParameter) : MetaM Bool := do
  match fn.consumeMData with
  | .fvar id =>
    match (← id.getDecl).value? (allowNondep := true) with
    | some value => holdsAction env value.getAppFn binder .action
    | none => return false
  | .const name _ =>
    if let some (.ctorInfo _) := env.find? name then
      return !(name == `Concrete.Memory.SSARenamingCheck.WorkPlan.mk && binder == `run)
    if actionRunners.contains name || isMatcherCore env name || recursiveEliminator env name then
      return false
    match declared with
    | .data => return true
    | .ownMonad => return !reviewedPrimitive env name
    | .action => return foreign env name && !reviewedPrimitive env name
  -- A lambda applied in place (a class field the projection unfolds to, a beta-redex) is scanned
  -- under its own binder types, like a project definition.
  | .lam .. => return !(declared matches .action)
  | _ => return false

/-- Whether a value of `type` holds a budgeted action inside data: an action occurs as a type
argument of the type, at any depth, as in `Option (WorkM α)`, `List (CheckM Unit)`,
`Except ε (WorkM α)`, `WorkM (WorkM α)` or `CheckM (List (WorkM α))`. An action type itself is not
a container (`WorkM (Except ε α)`, `ExceptT ε WorkM α`), and neither is a function type, whose
value is a closure that runs nothing until it is called. -/
private partial def actionContainer (type : Expr) : MetaM Bool := do
  let type ← whnf type
  if type.isForall then return false
  type.getAppArgs.anyM fun arg => do
    if !(← isType arg) then return false
    return (← heldAction arg) || (← actionContainer arg)

/-- Whether every evaluation path of `body` reads one of the locals `readers`. A conditional
(`ite`, `dite`, `cond`) or a matcher whose condition or discriminants do not read one must read
one in every branch or alternative; a `let` whose value is a closure (such as a `do` join point)
that reads one is itself a reader where it is called; any other term reads one if it mentions
it. A strict specification action that some path never reads was computed there for nothing: its
cost was paid by no one. -/
private partial def readsOnEveryPath (readers : List FVarId) (body : Expr) : MetaM Bool := do
  let mentions (term : Expr) := readers.any term.containsFVar
  let body := body.consumeMData
  unless mentions body do return false
  match body with
  | .letE name type value rest nondep =>
    if value.consumeMData.isLambda then
      withLetDecl name type value (nondep := nondep) fun bound => do
        let readers := if mentions value then bound.fvarId! :: readers else readers
        readsOnEveryPath readers (rest.instantiate1 bound)
    else if mentions value then return true
    else withLetDecl name type value (nondep := nondep) fun bound =>
      readsOnEveryPath readers (rest.instantiate1 bound)
  | .app .. =>
    let args := body.getAppArgs
    let branches (condition : Expr) (alternatives : List Expr) : MetaM Bool := do
      if mentions condition then return true
      alternatives.allM fun alternative =>
        lambdaTelescope alternative fun _ inner => readsOnEveryPath readers inner
    if body.isAppOfArity ``ite 5 || body.isAppOfArity ``dite 5 then
      return ← branches args[1]! [args[3]!, args[4]!]
    if body.isAppOfArity ``cond 4 then
      return ← branches args[1]! [args[2]!, args[3]!]
    if let some app ← matchMatcherApp? body then
      if app.remaining.any mentions then return true
      return ← branches (mkAppN app.motive app.discrs) app.alts.toList
    return true
  | _ => return true

/-- Every root is scanned under one term discipline. Every `let` value is scanned where it is
bound (including the non-dependent join points the `do` elaborator introduces), and a discarded
budgeted action is a finding. A projection's operand is scanned before the projection reduces.
A class projection at a budgeted monad is not unfolded: the action and continuation of a bind,
pure or map are scanned as written, because unfolding the monad implementation would erase a
discarded computation. Any other class projection is a call: its operands are scanned as
arguments, the dictionary is scanned unless it is a tree of instances (`instanceTree`), and only
the instance's field is unfolded, so an implementation that ignores an operand does not erase
the operand's work. Every other argument, including instance and typeclass arguments, is scanned,
except erased evidence (`specificationArgument`) and an equality dictionary a metered equality
operation pays for (`paidEqualityDictionary`); an instance dictionary is scanned in place where
it is held. Running a state-passing computation from a state (`SSAMetering.budgetRun`) or
building one by hand where one is expected (`SSAMetering.budgetState`) is a finding for any state
type and monad; reading `CheckM`'s private field (`CheckM.step`) is too. A budgeted action held as
data is a finding (`SSAMetering.storedAction`): an argument of action type that the callee holds
(`holdsAction`, by the callee and the parameter's declared type), an operand of action type of a
delayed partial application or of an instance tree, and any application whose type holds an
action as data (`actionContainer`). So is a specification action, which is strict, bound by a
`let` or a closure parameter that some path of its scope does not read
(`SSAMetering.discardedAction`, `readsOnEveryPath`). Name literals and empty arrays with a
numeral capacity are program constants. -/
private partial def scan (term : Expr) (seen : List Name := []) : MetaM (List Name) := do
  -- Proofs, types and type formers (such as a well-founded relation) are erased at runtime.
  if (← isProof term) || (← isType term) || (← isTypeFormer term) then return seen
  match term with
  | .lam name type body info =>
    withLocalDecl name info type fun arg => do
      -- A specification action is strict: a closure that ignores one, on any path, has paid
      -- nothing for it.
      let body := body.instantiate1 arg
      let seen ← if (← specificationAction type) && !(← readsOnEveryPath [arg.fvarId!] body)
        then pure (`SSAMetering.discardedAction :: seen) else pure seen
      scan body seen
  | .letE name type value body nondep =>
    let seen ← if ← forgesState type value
      then pure (`SSAMetering.budgetState :: seen) else pure seen
    -- A closure runs where it is called, so it is scanned at each use. Any other value is
    -- evaluated where it is bound, even when the body never reads it.
    let seen ← if value.consumeMData.isLambda then pure seen else
      let unusedAction := !body.hasLooseBVar 0 && (← budgetedAction (← inferType value))
      scan value (if unusedAction then `SSAMetering.discardedAction :: seen else seen)
    withLetDecl name type value (nondep := nondep) fun arg => do
      let body := body.instantiate1 arg
      -- A strict specification action is computed where it is bound, so every path of the body
      -- must read it: a branch that drops it has computed it without paying for it.
      let seen ← if !value.consumeMData.isLambda && body.containsFVar arg.fvarId! &&
          (← specificationAction (← inferType value)) && !(← readsOnEveryPath [arg.fvarId!] body)
        then pure (`SSAMetering.discardedAction :: seen) else pure seen
      scan body seen
  -- Follow dependent and non-dependent local closures alike, such as `do` join points.
  | .fvar id =>
    match (← id.getDecl).value? (allowNondep := true) with
    | some value => if value.consumeMData.isLambda then scan value seen else return seen
    | none => return seen
  | .mdata _ body => scan body seen
  | .proj `ConcreteSpec.WorkM 0 body =>
    scan body (`ConcreteSpec.WorkM.result :: seen)
  | .proj `ConcreteSpec.WorkM 1 body =>
    scan body (`ConcreteSpec.WorkM.cost :: seen)
  | .proj `Concrete.Memory.SSARenamingCheck.CheckM _ body =>
    scan body ((checkM ++ `step) :: seen)
  | .proj type index body =>
    let env ← getEnv
    if nativeBacked env type then
      -- The native conversion the projection compiles to, classified as unclassified.
      let field := (getStructureInfo? env type).bind (·.fieldNames[index]?)
      let projection := (field.bind (getProjFnForField? env type)).getD (type ++ `casesOn)
      return ← scan body (projection :: seen)
    let reduced ← withTransparency .default (whnf term)
    if reduced != term && (← configurationValue body) then return ← scan reduced seen
    let seen ← scan body seen
    if reduced == term then return seen else scan reduced seen
  | .app .. =>
    if nameLiteral term || fixedAllocation term then return seen
    let fn := term.getAppFn
    let callee := fn.constName?.getD .anonymous
    let args := term.getAppArgs
    -- A value that holds a budgeted action inside data, whatever builds it (a constructor, a
    -- generic helper, or a map of an action-returning function over an option, a list or an
    -- `Except`), has computed a strict specification action without paying for it, or holds a
    -- check outside the run that would charge it.
    let seen ← if ← actionContainer (← inferType term)
      then pure (`SSAMetering.storedAction :: seen) else pure seen
    if let some (index, arity) := transportValue callee then
      if let some value := args[index]? then
        let mut names ← scan value seen
        for arg in args.toList.drop arity do
          names ← scan arg names
        return names
    let env ← getEnv
    let projection := env.getProjectionFnInfo? callee
    let budgetedClass ← match projection with
      | some info => pure info.fromClass <&&> (args.extract 0 info.numParams).anyM budgetedMonad
      | none => pure false
    if !denied callee && !reviewedPrimitive env callee &&
        callee != `Concrete.Memory.SSARenamingCheck.EqualityWork.charge && !budgetedClass then
      let classField ← match projection with
        | some info =>
          if !info.fromClass then pure none
          else unfoldProjInst? (mkAppN fn (args.extract 0 (info.numParams + 1)))
        | none => pure none
      if let (some field, some info) := (classField, projection) then
        -- The operands are evaluated whatever the instance's field does with them: the field is
        -- applied to the operands and scanned as a call, under the same argument discipline as
        -- any other. The dictionary is consumed here, by the projection, so only the selected
        -- field runs; building a tree of instances (`instanceTree`) evaluates only its operands.
        -- Any other dictionary, such as an inline structure instance, is evaluated here and is
        -- scanned like any argument.
        let dictionary := args[info.numParams]!
        let mut names := seen
        match ← instanceTree dictionary with
        | some operands =>
          for operand in operands do
            -- The tree's dictionaries hold their operands, and only the selected field is scanned.
            if !(← isProof operand) && !(← isType operand) && (← heldAction (← inferType operand)) then
              names := `SSAMetering.storedAction :: names
            names ← scan operand names
        | none => names ← scan dictionary names
        return ← scan (mkAppN field (args.extract (info.numParams + 1) args.size)) names
      let configured ← match projection, projection.bind (args[·.numParams]?) with
        | some info, some operand => pure (!info.fromClass) <&&> configurationValue operand
        | _, _ => pure false
      if configured then
        let reduced ← withTransparency .default (whnf term)
        if reduced != term then return ← scan reduced seen
    let mut names ← scan fn seen
    let mut type ← inferType fn
    -- How each parameter is declared, in the callee's own type (`holdsAction`): for a constant
    -- or a lambda applied in place. A local head is followed through its value.
    let declaredActions ← if fn.consumeMData.isConst || fn.consumeMData.isLambda then
        forallBoundedTelescope type args.size fun params _ =>
          params.mapM fun param => do
            let declared ← param.fvarId!.getType
            return if ← heldAction declared then .action
              else if declared.isApp && params.contains declared.getAppFn then .ownMonad
              else .data
      else pure #[]
    let erasedParameters := match env.find? callee with
      | some (.ctorInfo info) => info.numParams
      | _ => (projection.map (·.numParams)).getD 0
    for (arg, index) in args.toList.zipIdx do
      if ← statePassing type then
        names := `SSAMetering.budgetRun :: names
      let .forallE binder domain body _ ← whnf type | throwError "invalid application {term}"
      if ← forgesState domain arg then
        names := `SSAMetering.budgetState :: names
      -- A budgeted action held as data (a structure field, a pair, list, option or `pure`),
      -- decided by the argument's type, the callee that receives it and the parameter's declared
      -- type (`holdsAction`): a strict
      -- specification action is computed without its cost reaching the running total, and a
      -- held check escapes the run that would charge it.
      if !(← isProof arg) && !(← isType arg) && (← heldAction (← inferType arg)) then
        if ← holdsAction env fn binder (declaredActions[index]?.getD .action) then
          names := `SSAMetering.storedAction :: names
      -- A metered equality operation pays for a reviewed equality dictionary with the
      -- `EqualityWork` dictionary of the same type, which is still scanned.
      let paid ← if metersEquality env callee &&
          (domain.isAppOf `DecidableEq || domain.isAppOf `BEq) then paidEqualityDictionary arg
        else pure none
      if let some values := paid then
        for value in values do
          names ← scan value names
      else unless index < erasedParameters do
        let delayed ← if !specificationArgument callee binder then pure none
          else if ← compiledUnused callee binder args.size then pure (some [])
          else delayedArgument callee binder arg
        match delayed with
        | some operands =>
          for operand in operands do
            -- The closure a partial application builds holds its operands.
            if !(← isProof operand) && !(← isType operand) && (← heldAction (← inferType operand)) then
              names := `SSAMetering.storedAction :: names
            names ← scan operand names
        | none => names ← scan arg names
      type := body.instantiate1 arg
    return names
  | .const name levels =>
    if nameLiteral term then return seen
    -- An instance dictionary (an instance whose value builds a structure) is a value whose
    -- fields run wherever the dictionary is used, so its definition is scanned in place, at the
    -- function holding it. A function-valued instance, such as a decision procedure, is reached
    -- as the operation it is. Definitions do not refer to themselves (recursion elaborates to
    -- eliminators), so the inlining terminates.
    let env ← getEnv
    if isInstanceCore env name then
      if let (some (.defnInfo info), .scanned) := (env.find? name, ← classify env name) then
        let value := info.value.instantiateLevelParams info.levelParams levels
        let dictionary ← lambdaTelescope value fun _ body => do
          let some ctor := body.getAppFn.constName? | return false
          return (env.find? ctor).any (· matches .ctorInfo _)
        if dictionary then return ← scan value seen
    return name :: seen
  | _ => return seen

private inductive Mutation where
  | canceledLength (owner : Name)
  | reverseBody
  | discardedWork
  | discardedCost
  | nestedRootFinish
  | repackOperand
  | discardedLoopWork
  | reverseAccumulator
  | reverseCoreRows
  | unusedLength
  | unusedAction
  | storedAction
  | ignoredAction
  | bareNameKey
  | reencodePackedLookup
  | projectLookupPair
  | forcedContext
  | finishBodyContext
  -- Zero-sized discovery, reached only through `candidates` and `proposal`.
  | joinPointTraversal
  | unusedValue
  | projectedPair
  | rawProjection
  | discardedPure
  | optionBind
  | exceptBind
  | identityBind
  | optionSeqLeft
  | nestedRun
  | appliedBudget
  | forgedBudget
  | genericRun
  | genericForge
  | checkProjection
  | checkCases
  | checkConstructor
  | partialLoop
  | whileLoop
  | repeatLoop
  | unmeteredEquality
  | unmeteredEqualityRun
  | externAllocator
  | unknownDefinition
  | unknownOpaque
  | implementedBy
  | nameConstruction
  | storedCheckAction
  | instanceArgument
  | statePure
  | stateAction
  | nativeProjection
  -- `let unused := probe`: the probe, a definition of this file, is reached and scanned.
  | reaches (probe : Name)
  -- The budget wrapper of zero-sized discovery.
  | runTwice
  | freshBudget
  | smuggledRunner
  -- The whole-budget wrapper of the producer's renaming check.
  | forgedProfile
  | sharedSuccessors
  -- The same, reached from a specification root.
  | reachesSpec (probe : Name)
  deriving Repr

private def Mutation.owner : Mutation → Name
  | .joinPointTraversal | .unusedValue | .projectedPair | .rawProjection | .discardedPure
  | .optionBind | .exceptBind | .identityBind | .optionSeqLeft | .nestedRun | .appliedBudget
  | .forgedBudget | .genericRun | .genericForge | .checkProjection | .checkCases
  | .checkConstructor | .partialLoop | .whileLoop | .repeatLoop | .unmeteredEquality
  | .unmeteredEqualityRun | .externAllocator | .unknownDefinition | .unknownOpaque
  | .implementedBy | .nameConstruction | .storedCheckAction | .instanceArgument | .statePure | .stateAction
  | .nativeProjection | .reaches _ =>
    `Concrete.SSA.ZSTErasure.functionProposal
  | .runTwice | .freshBudget | .smuggledRunner => `Concrete.SSA.ZSTErasure.candidates
  | .forgedProfile => `Concrete.Memory.SSARenamingCheck.checkProducerRenaming
  | .sharedSuccessors => `Concrete.Interfaces.Terminator.successors
  | .nestedRootFinish => `ConcreteSpec.StageInterface.AdmissionInput.prepare
  | .repackOperand => `ConcreteSpec.IndexedContext.inspectBindingTypeWithWork
  | .canceledLength owner => owner
  | .reverseCoreRows => `ConcreteSpec.StageInterface.convertCoreRowsFrom._f
  | .reverseAccumulator | .discardedLoopWork => `ConcreteSpec.Admission.emitSelectionWork._f
  | .forcedContext => `ConcreteSpec.StageInterface.projectPosition
  | .reencodePackedLookup | .projectLookupPair => `ConcreteSpec.IndexedContext.lookupPackedWithWork
  | .reverseBody | .discardedWork | .discardedCost | .unusedLength | .unusedAction | .storedAction
  | .ignoredAction | .bareNameKey | .finishBodyContext | .reachesSpec _ =>
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork

private def doubleReverse (rows : Expr) : MetaM Expr := do
  let backwards ← mkAppM ``List.reverse #[rows]
  mkAppM ``List.reverse #[backwards]

private def sourceProgramArg (args : Array Expr) : MetaM Expr := do
  let some src ← args.findM? (fun arg => do
    pure ((← inferType arg).isAppOf `ConcreteSpec.Surface1.SourceProgram))
    | throwError "public preparation control has no Slice 1 source"
  pure src

private def mutateSource (args : Array Expr) (body : Expr)
    (rewrite : Expr → MetaM Expr) : MetaM Expr := do
  let srcName := `ConcreteSpec.Surface1.SourceProgram
  let src ← sourceProgramArg args
  let field (fieldName : Name) := mkAppM (srcName ++ fieldName) #[src]
  let rebuilt ← mkAppM (srcName ++ `mk)
    #[← field `decls, ← field `name, ← field `nameSpan, ← rewrite (← field `body), ← field `closeBrace]
  pure (body.replaceFVar src rebuilt)

private def namedArg (args : Array Expr) (name : Name) : MetaM Expr := do
  let some arg ← args.findM? (fun arg => do pure ((← arg.fvarId!.getUserName) == name))
    | throwError m!"metering control has no argument {name}"
  pure arg

private def checkMonad : Expr := mkConst checkM

private def failureType : Expr := mkConst `Concrete.Memory.SSARenamingCheck.CheckFailure

/-- The declaration of a module-private name, by its user-facing name. -/
private def privateDecl (name : Name) : MetaM Name := do
  let found := (← getEnv).constants.fold (init := none) fun found decl _ =>
    if privateToUserName decl == name then some decl else found
  let some decl := found | throwError m!"metering control cannot find {name}"
  pure decl

/-- `let unused := Prod.snd (value, site)`: the value is built and evaluated with the carrier's
site, but neither run nor discarded as an action, so a control reports only the construction it
targets. A closed term would be a program constant. -/
private def evaluated (args : Array Expr) (value body : Expr) (type : Option Expr := none) :
    MetaM Expr := do
  let site ← args.findM? (fun arg => do pure ((← arg.fvarId!.getUserName) == `site))
  let some site := site | throwError "metering control has no argument site"
  let pair ← mkAppOptM ``Prod.mk #[type, none, value, site]
  pure (.letE `unused (← inferType site) (← mkAppM ``Prod.snd #[pair]) body true)

/-- `let unused := value` in front of the rest of the body. -/
private def unusedLet (value body : Expr) : MetaM Expr := do
  pure (.letE `unused (← inferType value) value body true)

/-- `do let _ ← action; body` in the SSA checker's monad. -/
private def discardThen (action body : Expr) : MetaM Expr := do
  let result := (← inferType action).appArg!
  let next ← withLocalDeclD `discarded result fun discarded => mkLambdaFVars #[discarded] body
  mkAppOptM ``Bind.bind #[checkMonad, none, result, none, action, next]

private def mutate (mutation : Mutation) (args : Array Expr) (body : Expr) : MetaM Expr := do
  match mutation with
  | .canceledLength owner =>
    let some rows ← args.findM? (fun arg => do pure ((← inferType arg).isAppOf `List))
      | throwError m!"metering control has no list argument in {owner}"
    let unpaid ← mkAppM ``List.length #[rows]
    -- The extra traversal contributes zero to the reported work.
    let delta ← mkAppM ``Nat.sub #[unpaid, unpaid]
    if (← inferType body).isAppOf `ConcreteSpec.WorkM then
      let unpaidWork ← mkAppM `ConcreteSpec.WorkM.charge #[delta]
      let next ← withLocalDeclD `ignored (mkConst ``Unit) fun ignored =>
        mkLambdaFVars #[ignored] body
      return ← mkAppM `ConcreteSpec.WorkM.bind #[unpaidWork, next]
    let value ← mkAppM ``Prod.fst #[body]
    let work ← mkAppM ``Prod.snd #[body]
    let spent ← mkAppM ``Nat.add #[work, delta]
    mkAppM ``Prod.mk #[value, spent]
  | .nestedRootFinish =>
    mkAppM `ConcreteSpec.WorkM.finish #[← mkAppM `ConcreteSpec.WorkM.pure #[body]]
  | .discardedCost =>
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let walked ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
    let discarded ← mkAppM `ConcreteSpec.WorkM.pure #[.proj `ConcreteSpec.WorkM 1 walked]
    let next ← withLocalDeclD `width (mkConst ``Nat) fun width => do
      let empty ← mkAppM ``Nat.ble #[width, mkNatLit 0]
      let extra ← mkAppM `ConcreteSpec.WorkM.charge #[mkNatLit 1]
      let afterCharge ← withLocalDeclD `charged (mkConst ``Unit) fun charged =>
        mkLambdaFVars #[charged] body
      let nonempty ← mkAppM `ConcreteSpec.WorkM.bind #[extra, afterCharge]
      mkLambdaFVars #[width] (← mkAppM ``cond #[empty, body, nonempty])
    mkAppM `ConcreteSpec.WorkM.bind #[discarded, next]
  | .repackOperand =>
    let some x ← args.findM? (fun arg => do
      pure ((← inferType arg).isConstOf `ConcreteSpec.Var))
      | throwError "operand repacking control has no identity"
    let packed ← mkAppM `ConcreteSpec.IndexedContext.packVar #[x]
    let next ← withLocalDeclD `packed (mkConst `ConcreteSpec.PackedVar) fun key => do
      let cached ← mkAppM `ConcreteSpec.IndexedContext.lookupPackedWithWork #[args[0]!, key]
      let planted := body.replace fun term =>
        if term.isAppOfArity `ConcreteSpec.IndexedContext.lookupPackedWithWork 2 then some cached
        else none
      if planted == body then throwError "operand repacking control did not replace a lookup"
      mkLambdaFVars #[key] planted
    mkAppM `ConcreteSpec.WorkM.bind #[packed, next]
  | .reverseBody => mutateSource args body doubleReverse
  | .discardedWork =>
    mutateSource args body fun rows => do
      let backwards ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
      let restored ← mkAppM `ConcreteSpec.WorkM.bind #[backwards,
        ← withLocalDeclD `backwards (← inferType rows) fun arg => do
          mkLambdaFVars #[arg] (← mkAppM `ConcreteSpec.WorkM.reverse #[arg])]
      mkAppM `ConcreteSpec.WorkM.result #[restored]
  | .reverseAccumulator | .reverseCoreRows =>
    let lists ← args.filterM fun arg => do pure ((← inferType arg).isAppOf `List)
    let some acc := lists[1]?
      | throwError "reversal control has no accumulator"
    pure (body.replaceFVar acc (← doubleReverse acc))
  | .discardedLoopWork =>
    let lists ← args.filterM fun arg => do pure ((← inferType arg).isAppOf `List)
    let some acc := lists[1]? | throwError "loop work control has no accumulator"
    let walked ← mkAppM `ConcreteSpec.WorkM.reverse #[acc]
    let unchanged ← mkAppM `ConcreteSpec.WorkM.pure #[acc]
    let next ← withLocalDeclD `discarded (← inferType acc) fun reversed =>
      mkLambdaFVars #[reversed] unchanged
    let unpaid ← mkAppM `ConcreteSpec.WorkM.bind #[walked, next]
    let projected ← mkAppM `ConcreteSpec.WorkM.result #[unpaid]
    let planted := body.replaceFVar acc projected
    if planted == body then throwError "loop work control did not replace the accumulator"
    pure planted
  | .unusedLength =>
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let unpaid ← mkAppM ``List.length #[rows]
    pure (.letE `unused (mkConst ``Nat) unpaid body true)
  | .unusedAction =>
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let unpaid ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
    pure (.letE `unused (← inferType unpaid) unpaid body true)
  | .ignoredAction =>
    -- `(fun _ => body) (WorkM.reverse rows)`: the action is computed for a closure that drops it.
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let action ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
    pure (mkApp (.lam `ignored (← inferType action) body .default) action)
  | .bareNameKey =>
    let spelling ← mkAppM `ConcreteSpec.Surface1.SourceProgram.name #[← sourceProgramArg args]
    let name ← mkAppM `ConcreteSpec.Name.mk #[spelling]
    let unpaid ← mkAppM `ConcreteSpec.NameTrie.key #[name]
    pure (.letE `unused (← inferType unpaid) unpaid body true)
  | .finishBodyContext =>
    let preparation := `ConcreteSpec.StageInterface.SurfacePreparation
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let measured ← mkAppM (preparation ++ `bodyContextWithWork) #[rows]
    let unpaid ← mkAppM (preparation ++ `bodyContext) #[rows]
    let replacement ← mkAppM `ConcreteSpec.WorkM.pure #[unpaid]
    let planted := body.replace fun term => if term == measured then some replacement else none
    if planted == body then throwError "finish control did not replace the measured diagnostic pre-scan"
    pure planted
  | .reencodePackedLookup =>
    let some key ← args.findM? (fun arg => do
      pure ((← inferType arg).isConstOf `ConcreteSpec.PackedVar))
      | throwError "packed lookup control has no packed identity"
    let cached ← mkAppM `ConcreteSpec.PackedVar.encoded #[key]
    let identity ← mkAppM `ConcreteSpec.PackedVar.identity #[key]
    let env ← getEnv
    let encoder := env.constants.fold (init := none) fun found name _ =>
      if privateToUserName name == `ConcreteSpec.IndexedContext.keyWork then some name else found
    let some encoder := encoder | throwError "packed lookup control cannot find the encoder"
    let encoded ← mkAppM encoder #[identity]
    let next ← withLocalDeclD `encoded (← inferType cached) fun bits => do
      let planted := body.replace fun term => if term == cached then some bits else none
      if planted == body then throwError "packed lookup control did not replace the cached path"
      mkLambdaFVars #[bits] planted
    mkAppM `ConcreteSpec.WorkM.bind #[encoded, next]
  | .projectLookupPair =>
    let #[ctx, key] := args | throwError "pair projection control needs a context and key"
    let path ← mkAppM `ConcreteSpec.PackedVar.encoded #[key]
    let entries ← mkAppM `ConcreteSpec.IndexedContext.entries #[ctx]
    let measured ← mkAppM `ConcreteSpec.NameTrie.lookup #[path, entries]
    let result ← mkAppM ``Prod.fst #[measured]
    mkAppM `ConcreteSpec.WorkM.pure #[result]
  | .forcedContext =>
    let some row := args[0]? | throwError "position projection control has no discharge argument"
    let env ← getEnv
    let owner := env.constants.fold (init := none) fun found name _ =>
      if privateToUserName name == `ConcreteSpec.IndexedContext.PendingDischarge.context then
        some name
      else found
    let some field := owner | throwError "position projection control cannot read the indexed context"
    let indexed ← mkAppM field #[row]
    let context ← mkAppM `ConcreteSpec.IndexedContext.snapshot #[indexed]
    pure (.letE `unused (← inferType context) context body true)
  | .joinPointTraversal =>
    -- `let seeds ← match ...` makes the rest of the function a non-dependent join point.
    let links := `Concrete.SSA.ZSTErasure.seedLinks
    let row := mkApp2 (.const ``Prod [Level.zero, Level.zero]) (mkConst `ConcreteSpec.Core.BlockId)
      (mkConst `Concrete.Interfaces.ZSTAction)
    let planted := body.replace fun term =>
      if term.isAppOf links then
        let operands := term.getAppArgs
        let rows := operands[operands.size - 2]!
        some (mkAppN term.getAppFn (operands.set! (operands.size - 2)
          (mkApp2 (.const ``List.reverse [Level.zero]) row rows)))
      else none
    if planted == body then throwError "join point control did not reach the seed links"
    pure planted
  | .unusedValue =>
    let unpaid ← mkAppM ``List.reverse #[← namedArg args `locals]
    pure (.letE `unused (← inferType unpaid) unpaid body true)
  | .projectedPair =>
    let locals ← namedArg args `locals
    let pair ← mkAppM ``Prod.mk #[locals, ← mkAppM ``List.reverse #[locals]]
    let planted := body.replaceFVar locals (← mkAppM ``Prod.fst #[pair])
    if planted == body then throwError "projection control did not replace the locals"
    pure planted
  | .rawProjection =>
    -- A primitive projection, not the projection function `Prod.fst`.
    let locals ← namedArg args `locals
    let pair ← mkAppM ``Prod.mk #[locals, ← mkAppM ``List.reverse #[locals]]
    let planted := body.replaceFVar locals (.proj ``Prod 0 pair)
    if planted == body then throwError "raw projection control did not replace the locals"
    pure planted
  | .discardedPure =>
    let unpaid ← mkAppM ``List.reverse #[← namedArg args `locals]
    discardThen (← mkAppOptM ``Pure.pure #[checkMonad, none, none, unpaid]) body
  | .optionBind =>
    -- `(do let _ ← some locals.reverse; some locals : Option _)`
    let locals ← namedArg args `locals
    let unpaid ← mkAppM ``Option.some #[← mkAppM ``List.reverse #[locals]]
    let next ← withLocalDeclD `discarded (← inferType locals) fun discarded => do
      mkLambdaFVars #[discarded] (← mkAppM ``Option.some #[locals])
    unusedLet (← mkAppM ``Bind.bind #[unpaid, next]) body
  | .exceptBind =>
    let locals ← namedArg args `locals
    let ok (value : Expr) := mkAppOptM ``Except.ok #[mkConst ``Unit, none, value]
    let unpaid ← ok (← mkAppM ``List.reverse #[locals])
    let next ← withLocalDeclD `discarded (← inferType locals) fun discarded => do
      mkLambdaFVars #[discarded] (← ok locals)
    unusedLet (← mkAppM ``Bind.bind #[unpaid, next]) body
  | .identityBind =>
    -- `Id.run do let _ ← pure locals.reverse; pure locals`
    let locals ← namedArg args `locals
    let identity := mkConst ``Id [Level.zero]
    let pure (value : Expr) := mkAppOptM ``Pure.pure #[identity, none, none, value]
    let unpaid ← pure (← mkAppM ``List.reverse #[locals])
    let next ← withLocalDeclD `discarded (← inferType locals) fun discarded => do
      mkLambdaFVars #[discarded] (← pure locals)
    let action ← mkAppOptM ``Bind.bind #[identity, none, none, none, unpaid, next]
    unusedLet (← mkAppM ``Id.run #[action]) body
  | .optionSeqLeft =>
    -- `some locals <* some locals.reverse`
    let locals ← namedArg args `locals
    let unpaid ← withLocalDeclD `unit (mkConst ``Unit) fun unit => do
      mkLambdaFVars #[unit] (← mkAppM ``Option.some #[← mkAppM ``List.reverse #[locals]])
    unusedLet (← mkAppM ``SeqLeft.seqLeft #[← mkAppM ``Option.some #[locals], unpaid]) body
  | .nestedRun =>
    let charge ← mkAppM `Concrete.Memory.SSARenamingCheck.tick #[← namedArg args `site]
    unusedLet (← mkAppM (checkM ++ `run) #[charge, mkNatLit 1000000]) body
  | .appliedBudget =>
    unusedLet (mkApp (mkConst ``SSAMetering.Probe.opaqueAction) (mkNatLit 1000000)) body
  | .forgedBudget =>
    -- A lambda where a state-passing action is expected.
    let action := mkApp3 (mkConst ``StateT [Level.zero, Level.zero]) (mkConst ``Nat)
      (mkApp (mkConst ``Except [Level.zero, Level.zero]) (mkConst ``Unit)) (mkConst ``Unit)
    let forged ← withLocalDeclD `remaining (mkConst ``Nat) fun remaining => do
      let pair ← mkAppM ``Prod.mk #[mkConst ``Unit.unit, mkNatLit 1000000]
      mkLambdaFVars #[remaining] (← mkAppOptM ``Except.ok #[mkConst ``Unit, none, pair])
    evaluated args forged body action
  | .genericRun =>
    unusedLet (← mkAppM ``SSAMetering.Probe.runFrom
      #[mkConst ``SSAMetering.Probe.opaqueAction, mkNatLit 1000000]) body
  | .genericForge =>
    let next ← withLocalDeclD `remaining (mkConst ``Nat) fun remaining => do
      mkLambdaFVars #[remaining] (← mkAppM ``HAdd.hAdd #[remaining, mkNatLit 1000000])
    evaluated args (← mkAppOptM ``SSAMetering.Probe.forge #[none, mkConst ``Unit, next]) body
  | .checkProjection =>
    let charge ← mkAppM `Concrete.Memory.SSARenamingCheck.tick #[← namedArg args `site]
    evaluated args (.proj checkM 0 charge) body
  | .checkCases =>
    let charge ← mkAppM `Concrete.Memory.SSARenamingCheck.tick #[← namedArg args `site]
    let stepType ← mkArrow (mkConst ``Nat)
      (mkApp2 (mkConst ``Except [Level.zero, Level.zero]) failureType
        (mkApp2 (mkConst ``Prod [Level.zero, Level.zero]) (mkConst ``Unit) (mkConst ``Nat)))
    -- The minor premise binds both fields: the step and its private metering proof.
    let step ← withLocalDeclD `step stepType fun step => do
      let meteredType ← inferType (mkConst ``SSAMetering.Probe.opaqueStep_metered)
      let meteredType := meteredType.replace fun term =>
        if term.isConstOf ``SSAMetering.Probe.opaqueStep then some step else none
      withLocalDeclD `metered meteredType fun metered => mkLambdaFVars #[step, metered] (mkNatLit 0)
    let motive ← withLocalDeclD `check (mkApp checkMonad (mkConst ``Unit)) fun check =>
      mkLambdaFVars #[check] (mkConst ``Nat)
    unusedLet (mkApp4 (.const (checkM ++ `casesOn) [Level.one]) (mkConst ``Unit) motive charge step) body
  | .checkConstructor =>
    -- Run, not held, so that only the constructor is reported.
    discardThen (mkApp3 (mkConst (← privateDecl (checkM ++ `mk))) (mkConst ``Unit)
      (mkConst ``SSAMetering.Probe.opaqueStep) (mkConst ``SSAMetering.Probe.opaqueStep_metered)) body
  | .partialLoop =>
    unusedLet (mkApp2 (mkConst ``SSAMetering.Probe.spin) (mkNatLit 1000000) (mkNatLit 0)) body
  | .whileLoop => discardThen (mkApp (mkConst ``SSAMetering.Probe.whileCheck) (mkNatLit 1000000)) body
  | .repeatLoop => unusedLet (mkApp (mkConst ``SSAMetering.Probe.repeatCount) (mkNatLit 1000000)) body
  | .unmeteredEquality =>
    let locals ← namedArg args `locals
    let dictionary ← mkAppM ``SSAMetering.Probe.reversingEq #[locals]
    discardThen (← mkAppOptM `Concrete.Memory.SSARenamingCheck.meteredEq
      #[mkConst ``Bool, dictionary, none, ← namedArg args `site, mkConst ``true, mkConst ``false]) body
  | .unmeteredEqualityRun =>
    let site ← namedArg args `site
    let dictionary ← mkAppM ``SSAMetering.Probe.runningEq #[site]
    discardThen (← mkAppOptM `Concrete.Memory.SSARenamingCheck.meteredEq
      #[mkConst ``Bool, dictionary, none, site, mkConst ``true, mkConst ``false]) body
  | .externAllocator =>
    -- A capacity read from the carrier, not a numeral.
    let capacity ← mkProjection (← mkProjection (← namedArg args `site) `block) `id
    unusedLet (← mkAppOptM ``Array.emptyWithCapacity #[mkConst ``Nat, capacity]) body
  | .unknownDefinition =>
    unusedLet (← mkAppM ``Option.isNone #[← mkAppM ``Option.some #[← namedArg args `site]]) body
  | .unknownOpaque => unusedLet (mkApp (mkConst ``SSAMetering.Probe.unknown) (mkNatLit 1000000)) body
  | .implementedBy =>
    unusedLet (mkApp (mkConst ``SSAMetering.Probe.disguised) (mkNatLit 1000000)) body
  | .nameConstruction =>
    -- `Name.str .anonymous site.fn.name.text`: a name built from the carrier, not a literal.
    let fn ← mkProjection (← namedArg args `site) `fn
    let spelling ← mkProjection (← mkProjection fn `name) `text
    unusedLet (mkApp2 (mkConst ``Lean.Name.str) (mkConst ``Lean.Name.anonymous) spelling) body
  | .storedCheckAction | .storedAction =>
    -- `let box := [WorkM.reverse rows]`: a strict specification action built as data.
    let rows ← match mutation with
      | .storedAction => mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
      | _ => namedArg args `locals
    let action ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
    unusedLet (← mkListLit (← inferType action) [action]) body
  | .instanceArgument =>
    -- `@Functor.map Option ⟨mapOption, reversingMapConst locals⟩ _ _ id (some site)`: the
    -- dictionary is a constructor application, so the projection unfolds to `mapOption`.
    let site ← namedArg args `site
    let option := mkConst ``Option [Level.zero]
    let dictionary ← mkAppOptM ``Functor.mk #[option, mkConst ``SSAMetering.Probe.mapOption,
      ← mkAppM ``SSAMetering.Probe.reversingMapConst #[← namedArg args `locals]]
    let identity ← withLocalDeclD `x (← inferType site) fun x => mkLambdaFVars #[x] x
    unusedLet (← mkAppOptM ``Functor.map #[option, dictionary, none, none, identity,
      ← mkAppM ``Option.some #[site]]) body
  | .statePure =>
    -- `(pure (fun _ => .ok ((), 1000000)) : Option (StateT Nat (Except Unit) Unit))`
    let action := mkApp3 (mkConst ``StateT [Level.zero, Level.zero]) (mkConst ``Nat)
      (mkApp (mkConst ``Except [Level.zero, Level.zero]) (mkConst ``Unit)) (mkConst ``Unit)
    let forged ← withLocalDeclD `remaining (mkConst ``Nat) fun remaining => do
      let pair ← mkAppM ``Prod.mk #[mkConst ``Unit.unit, mkNatLit 1000000]
      mkLambdaFVars #[remaining] (← mkAppOptM ``Except.ok #[mkConst ``Unit, none, pair])
    unusedLet (← mkAppOptM ``Pure.pure #[mkConst ``Option [Level.zero], none, action, forged]) body
  | .stateAction =>
    -- `let unused : StateT Nat (Except Unit) Unit := opaqueAction`, never run.
    let action := mkConst ``SSAMetering.Probe.opaqueAction
    pure (.letE `unused (← inferType action) action body true)
  | .runTwice | .freshBudget | .forgedProfile | .smuggledRunner =>
    let some run := body.find? (·.isAppOfArity (checkM ++ `run) 3)
      | throwError "wrapper control has no run of a check"
    let check := run.appFn!.appArg!
    let budget := run.appArg!
    let planted ← match mutation with
      | .runTwice =>
        -- `let again := fun _ => run; let first := again (); body[run := again ()]`
        let result ← inferType run
        withLetDecl `again (← mkArrow (mkConst ``Unit) result) (.lam `_ (mkConst ``Unit) run .default)
          fun again => do
            let call := mkApp again (mkConst ``Unit.unit)
            let rest := body.replace fun term => if term == run then some call else none
            mkLetFVars #[again] (.letE `first result call rest true)
      | .forgedProfile =>
        -- `{ profile with maxSSAWork := 1000000000 }.maxSSAWork`
        let profile := budget.consumeMData.appArg!
        let field (name : Name) := mkAppM (`Concrete.Interfaces.Profile ++ name) #[profile]
        let forged ← mkAppM `Concrete.Interfaces.Profile.mk #[← field `backend, ← field `backendTarget,
          ← field `maxBIRSlots, ← field `maxImageStackBytes, mkNatLit 1000000000]
        let forgedRun := mkApp run.appFn! (← mkAppM `Concrete.Interfaces.Profile.maxSSAWork #[forged])
        pure (body.replace fun term => if term == run then some forgedRun else none)
      | .freshBudget =>
        -- `check.run profile.maxSSAWork` in place of the handed `remaining`: a fresh budget.
        let profile ← namedArg args `profile
        let freshRun := mkApp run.appFn! (← mkAppM `Concrete.Interfaces.Profile.maxSSAWork #[profile])
        pure (body.replace fun term => if term == run then some freshRun else none)
      | _ =>
        -- `let runner := fun k => k.run profile.maxSSAWork; body[run := runner (useRunner
        -- runner check)]`: the wrapper names the runner once, and hands it to metered code.
        let checkType ← inferType check
        let runnerType ← mkArrow checkType (← inferType run)
        let runnerValue ← withLocalDeclD `k checkType fun k => do
          mkLambdaFVars #[k] (← mkAppM (checkM ++ `run) #[k, budget])
        withLetDecl `runner runnerType runnerValue fun runner => do
          let smuggled := mkApp runner (← mkAppM ``SSAMetering.Probe.useRunner #[runner, check])
          mkLetFVars #[runner] (body.replace fun term => if term == run then some smuggled else none)
    if planted == body then throwError "wrapper control did not change the wrapper"
    pure planted
  | .sharedSuccessors => mkAppM ``List.reverse #[body]
  | .nativeProjection =>
    -- A primitive projection of the array of blocks: the compiler copies it to a list.
    let blocks ← mkProjection (← namedArg args `graph) `blocks
    unusedLet (.proj ``Array 0 blocks) body
  | .reaches probe | .reachesSpec probe => unusedLet (mkConst probe) body

/-- The constants a scanned definition reaches: those its value names, and the definition the
compiler substitutes for it (`@[csimp]`), which is classified in turn. `classify` admits no
`implemented_by`, `@[extern]` or `opaque` constant for scanning. -/
private def dependencies (name : Name) (mutation : Option Mutation) : MetaM (List Name) := do
  let env ← getEnv
  let some (.defnInfo defn) := env.find? name | return []
  let replacement ← Compiler.CSimp.replaceConstant? env
    (mkConst name (defn.levelParams.map Level.param))
  let runtime := (replacement.bind Expr.constName?).toList
  let runtime ← if ← forgesState defn.type defn.value
    then pure (`SSAMetering.budgetState :: runtime) else pure runtime
  if let some plant := mutation.filter (fun item => item.owner == privateToUserName name) then
    lambdaTelescope defn.value fun args body => do
      scan (← mutate plant args body) runtime
  else
    scan defn.value runtime

/-- The recursive definitions below pay per step, including loops paid by
their callees. Operand checks tick once per operand, before a literal read that charges nothing
else.
Generated case projections are listed separately in boundedDependency. -/
private def reviewedRecursion (parent name : Name) : Bool :=
  let check := `Concrete.Memory.SSARenamingCheck
  let static := `Concrete.Memory.SSAStaticCheck
  let zst := `Concrete.SSA.ZSTErasure
  let parent := privateToUserName parent
  (name == `List.brecOn &&
    (parent == `ConcreteSpec.NameTrie.indexDeclarationsWork ||
      parent == `ConcreteSpec.NameTrie.lookupWithWork ||
      parent == `ConcreteSpec.NameTrie.insertWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextFrom ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.body0Work ||
      parent == `ConcreteSpec.WorkM.reverseInto ||
      parent == `ConcreteSpec.IndexedContext.incrementPath ||
      parent == `ConcreteSpec.Admission.emitSelectionWork ||
      parent == `ConcreteSpec.IndexedContext.snapshotRowsWithWork ||
      parent == `ConcreteSpec.StageInterface.convertCoreRowsFrom ||
      [`ConcreteSpec.IndexedContext.readAtomsWithWork,
       `ConcreteSpec.StageInterface.packAtomKeys,
       `ConcreteSpec.StageInterface.packBindingsFrom,
       `ConcreteSpec.IndexedContext.emitPendingWithWork,
       `ConcreteSpec.StageInterface.operandSpanWithWork,
       `ConcreteSpec.StageInterface.straightOperationsFrom,
       `ConcreteSpec.StageInterface.bindingOriginsFrom].contains parent ||
      [`ConcreteSpec.StageInterface.rowWithWork, `ConcreteSpec.StageInterface.findBindingWithWork,
       `ConcreteSpec.StageInterface.locatedRowsWithWork, `ConcreteSpec.StageInterface.relatedWithWork].contains parent ||
      [static ++ `matchFunctionAdds, static ++ `checkFrameRows].contains parent ||
      -- Each address place is checked by `checkPlace`, which ticks before anything else, and
      -- destructure bindings tick once per field.
      [`checkBlocks, `checkFunctions, `checkPlanRows, `walk, `indexClosureRows, `checkPlaces, `checkBindings,
       `CheckEnv.checkBindings, `CheckEnv.ofSlotsMetered, `checkOperands,
       `Terminal.checkParams, `Terminal.checkSlots
      ].any (fun op => parent == check ++ op))) ||
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.expr0Work &&
    name == `ConcreteSpec.Surface0.Expr.brecOn) ||
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.expr1Work &&
    name == `ConcreteSpec.Surface1.Expr.brecOn) ||
  (parent == static ++ `equalLayout && name == `ConcreteSpec.StageInterface.Layout.brecOn) ||
  (name == `Nat.brecOn &&
    parent == `ConcreteSpec.StageInterface.earlyLiteralBytes) ||
  (parent == check ++ `flood && name == `Nat.brecOn) ||
  -- Zero-sized discovery pays one tick per visited row, trie node or frontier entry.
  (name == `List.brecOn &&
    [`scanOps, `scanBlocks, `seedRoots, `seedLinks, `reachRoots,
     `reachTokens, `components, `memberRows, `fileActions, `replayActions, `rootStates,
     `tokenStates, `claimTargets, `claimComponents, `functionsProposal
    ].any (fun op => parent == zst ++ op)) ||
  (name == `Nat.brecOn && [`expand, `claimFrom].any (fun op => parent == zst ++ op)) ||
  (parent == check ++ `argumentEvents && name == `Concrete.Interfaces.Args.brecOn) ||
  -- Operand checking ticks once per operand, before a literal read that charges nothing else.
  (parent == check ++ `checkArgs && name == `Concrete.Interfaces.Args.brecOn)

/-- Generated case projections consume one constructor. Plain-add
classification uses a fixed pattern of two Args constructors and a list shape
test. Load matching inspects a single body head. Binding event append prefixes contain at most two events each, and
the call and return cases traverse at most one optional destination or read. -/
private def boundedDependency (env : Environment) (parent name : Name) : Bool :=
  let parent := privateToUserName parent
  let check := `Concrete.Memory.SSARenamingCheck
  let singleCase := name.toString.endsWith ".casesOn" &&
    name.getPrefix != `ConcreteSpec.WorkM && privateToUserName name.getPrefix != checkM &&
    !nativeBacked env name.getPrefix &&
    match env.find? name.getPrefix with
    | some (.inductInfo _) => true
    | _ => false
  -- These derived enum decisions compare constructor tags. The payload
  -- comparisons in the guard plan and incoming slots are reserved at their
  -- call sites before the decisions execute.
  let tagEquality := [`Concrete.Interfaces.instDecidableEqCheckDisposition,
    `Concrete.Interfaces.instDecidableEqStorageClass, `Concrete.Interfaces.instDecidableEqReadMode,
    `ConcreteSpec.Core.instDecidableEqIntTy, `ConcreteSpec.Core.instDecidableEqTrapKind].contains parent
  let paidEquality :=
    (parent == `Concrete.Memory.SSAStaticCheck.readsValue && name == `instDecidableEqNat) ||
    ([`Concrete.Memory.SSAStaticCheck.guardShapePlan, `Concrete.Memory.SSAStaticCheck.targetGuardPlan].contains parent &&
      [`instDecidableEqNat, `ConcreteSpec.Core.instDecidableEqBlockId].contains name) ||
    (parent == check ++ `checkIncomingSlots && name == `ConcreteSpec.Core.instDecidableEqPlaceId) ||
    (parent == check ++ `starts && name == `ConcreteSpec.Core.instDecidableEqBlockId) ||
    -- The residual guard charges both edge targets before deciding they differ.
    (parent == check ++ `checkGuard && name == `ConcreteSpec.Core.instDecidableEqBlockId)
  -- The only string comparison in the diagnostic pre-scan is with the
  -- fixed spelling `abort`. The pre-scan charges its bytes at that call.
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextFrom._f &&
    name == `instDecidableEqString) ||
  -- This projection recognizes only the outer expression constructor.
  (parent == `ConcreteSpec.Surface1.Expr.materialized._sparseCasesOn_1 &&
    name == `ConcreteSpec.Surface1.Expr.rec) ||
  -- The only string comparisons at these sites use fixed grammar spellings.
  (name == `instDecidableEqString &&
    [`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0Work._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.body0Work._f,
     `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.body1RowWithWork,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkBinderWithWork].contains parent) ||
  -- The same fixed reservation tables are charged at the declaration and binder checks.
  (name == `ConcreteSpec.Surface0.instDecidableUnreservedLocalName &&
    [`ConcreteSpec.StageInterface.SurfacePreparation.body0Work._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkDeclarationWork,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkBinderWithWork].contains parent) ||
  -- Refusal rendering compares identities only after checking their widths.
  ([`ConcreteSpec.StageInterface.hasBinding, `ConcreteSpec.StageInterface.hasBinding._lam_0].contains parent &&
    [`ConcreteSpec.instDecidableEqVar, `Nat.beq, `instDecidableEqNat].contains name) ||
  -- These projected types describe early operands; the corresponding evaluator is unused.
  (name == `ConcreteSpec.StageInterface.earlyOperands &&
    [`ConcreteSpec.StageInterface.earlySafety.match_3,
     `ConcreteSpec.StageInterface.earlyOperationWorkSize.match_1].contains parent) ||
  -- The early safety check looks at an outer expression tag. Its integer
  -- descriptor reserves the input width and a fixed maximum of eight bytes.
  (parent == `ConcreteSpec.StageInterface.earlySafety._sparseCasesOn_4 &&
    name == `ConcreteSpec.StageInterface.EarlyExpr.rec) ||
  (parent == `ConcreteSpec.StageInterface.earlyIntRead &&
    [`ConcreteSpec.Core.toBits, `ConcreteSpec.Core.IntTy.byteSize,
     `ConcreteSpec.Core.instDecidableEqIntTy].contains name) ||
  (parent == `ConcreteSpec.StageInterface.earlyLiteralBytes._f &&
    [`Nat.div, `Nat.mod, `Nat.modCore, `UInt8.ofNat].contains name) ||
  (parent == `ConcreteSpec.IndexedContext.requireStraightTypeWithWork &&
    name == `ConcreteSpec.instDecidableEqTy) ||
  (parent == `ConcreteSpec.IndexedContext.permitsAdditionWithWork &&
    [`ConcreteSpec.instDecidableEqIntTy, `ConcreteSpec.IntTy.min, `ConcreteSpec.IntTy.max].contains name) ||

  (parent == `ConcreteSpec.StageInterface.CoreInput.decodePacked &&
    name == `ConcreteSpec.Core.instDecidableEqSliceId) ||
  (name == `Array.push &&
    [`ConcreteSpec.StageInterface.AdmissionView.originTableWithWork,
     `ConcreteSpec.StageInterface.bindingOriginsFrom._f,
     `ConcreteSpec.StageInterface.appendOperation, `ConcreteSpec.PackedVars.append].contains parent) ||
  (name == `Nat.mul &&
    [`ConcreteSpec.IndexedContext.inferAtomTypeWithWork,
     `ConcreteSpec.IndexedContext.knownAddWithWork,
     `ConcreteSpec.IndexedContext.permitsAdditionWithWork].contains parent) ||

  (parent == `ConcreteSpec.StageInterface.earlySafetyWithWork && name == `Nat.mul) ||
  (parent == `ConcreteSpec.Core.KeyConstruct.countsToward &&
    name == `ConcreteSpec.Core.instDecidableEqConstructKind) ||
  (parent == `ConcreteSpec.checkDeclarationWork && name == `ConcreteSpec.instDecidableEqName) ||
  (parent == `ConcreteSpec.IndexedContext.atomBoundsWithWork &&
    [`ConcreteSpec.IntTy.min, `ConcreteSpec.IntTy.max].contains name) ||
  (name == `ConcreteSpec.instDecidableEqIntTy && [
    `ConcreteSpec.IndexedContext.inferStraightAddWithWork,
    `ConcreteSpec.IndexedContext.knownAddWithWork].contains parent) ||
  (name == `ConcreteSpec.IntTy.inRange && [
    `ConcreteSpec.IndexedContext.inferAtomTypeWithWork,
    `ConcreteSpec.IndexedContext.knownAddWithWork].contains parent) ||
  singleCase || paidEquality || (tagEquality && name == `instDecidableEqNat) ||
    -- Source priorities are the fixed numerals 0, 1 and 2.
    (parent == `Concrete.Memory.SSAStaticCheck.orderSources &&
      [`Nat.beq, `instDecidableEqNat].contains name) ||
    (name == `Nat.mul &&
      parent == check ++ `reachUsing) ||
    -- A cached reservation's units: two runtime products, and the units of the fact's type,
    -- which walk its module path once; the reservation charges at least that many units.
    (parent == check ++ `BindingTally.units && [`Nat.mul, check ++ `tyUnits].contains name) ||
    ([`Concrete.Memory.SSAStaticCheck.equalFields._sparseCasesOn_1,
      `Concrete.Memory.SSAStaticCheck.equalFields._sparseCasesOn_2].contains parent &&
      name == `ConcreteSpec.StageInterface.LayoutFields.rec) ||
    (name == `List.rec &&
      ([`Terminal.checkParams._sparseCasesOn_3, `Terminal.checkParams._sparseCasesOn_4,
        `checkLoad._sparseCasesOn_1, `supportedInstruction._sparseCasesOn_1,
        `supportedInstruction._sparseCasesOn_4,
        -- The assignment check reuses the lifetime check's case projection on the body head.
        `checkLifetime._sparseCasesOn_3, `checkBindings._sparseCasesOn_3].any (fun op => parent == check ++ op) ||
       [`Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_3,
        `Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_6].contains parent)) ||
    (name == `Concrete.Interfaces.Args.rec &&
      [`Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_7,
       `Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_8].contains parent) ||
    (name == `List.append &&
      [check ++ `instructionEvents, check ++ `argumentEvents._f].contains parent) ||
    (name == `List.flatMap && [check ++ `instructionEvents, check ++ `terminatorEvents].contains parent)

/-- The binding-requirement evaluators. Each walks the graph or its cached rows for a query and
is admitted only after the reservation that charged that query. -/
private def evaluator (name : Name) : Bool :=
  [`evaluateBindingRequirements, `evaluateCachedRequirements].any fun op =>
    privateToUserName name == `Concrete.Memory.SSARenamingCheck ++ op

/-- The reservations that return the query they charged: the reference's, the first fact's (which
builds the cache) and a later fact's from the cache. Their own bodies are audited like any other
dependency; `bindingRequirementsMetered_eq_first` and `bindingRequirementsMetered_eq_charged`
prove their units equal to the reference's. -/
private def reservation (name : Name) : Bool :=
  [`reserveBlocks, `reserveFirst, `reserveCached].any fun op =>
    privateToUserName name == `Concrete.Memory.SSARenamingCheck ++ op

/-- `term` is a projection of a variable in `reserved`. -/
private partial def fromReservation (reserved : List FVarId) : Expr → Bool
  | .fvar id => reserved.contains id
  | .proj _ _ body | .mdata _ body => fromReservation reserved body
  | term =>
    [`Subtype.val, `Prod.fst, `Prod.snd].any (term.isAppOfArity · 3) &&
      fromReservation reserved term.appArg!

/-- Every evaluator application in `term` takes as its query (its last argument) a projection of
the value a reservation returned to an enclosing `bind`: the evaluation reads that result, so in
`CheckM` it runs only after the reservation succeeded. `reserved` lists the variables bound to
reservation results. An evaluator used other than applied to all its arguments is refused. Proofs
and types are not compiled and are skipped. -/
private partial def evaluatesReserved (term : Expr) (reserved : List FVarId := []) : MetaM Bool := do
  if (← isProof term) || (← isType term) then return true
  match term with
  | .lam name type body info =>
    withLocalDecl name info type fun arg => evaluatesReserved (body.instantiate1 arg) reserved
  | .letE name type value body nondep =>
    unless ← evaluatesReserved value reserved do return false
    withLetDecl name type value (fun arg => evaluatesReserved (body.instantiate1 arg) reserved) nondep
  | .mdata _ body | .proj _ _ body => evaluatesReserved body reserved
  | .const name _ => return !evaluator name
  | .app .. =>
    let fn := term.getAppFn
    let args := term.getAppArgs
    let callee := fn.constName?.getD .anonymous
    if evaluator callee then
      let some query := args.back? | return false
      let arity ← forallTelescope (← inferType fn) fun binders _ => pure binders.size
      unless args.size == arity && fromReservation reserved query do return false
      return ← args.pop.allM (evaluatesReserved · reserved)
    if callee == `Bind.bind && args.size == 6 && reservation (args[4]!.getAppFn.constName?.getD .anonymous) then
      if let .lam name type body info := args[5]! then
        unless ← (args.extract 0 5).allM (evaluatesReserved · reserved) do return false
        return ← withLocalDecl name info type fun arg =>
          evaluatesReserved (body.instantiate1 arg) (arg.fvarId! :: reserved)
    (fn :: args.toList).allM (evaluatesReserved · reserved)
  | _ => return true

private def evaluatesReservedIn (parent : Name) : MetaM Bool := do
  match (← getEnv).find? parent with
  | some (.defnInfo defn) => evaluatesReserved defn.value
  | _ => return false

private def measuredEntry (root : Name) : Option (Name × Nat) :=
  match root with
  | `ConcreteSpec.StageInterface.CoreInput.checkStatic =>
    some (`ConcreteSpec.StageInterface.CoreInput.checkStaticWithWork, 2)
  | `ConcreteSpec.Admission.checkInput =>
    some (`ConcreteSpec.Admission.checkInputWithWork, 2)
  | `ConcreteSpec.StageInterface.AdmissionInput.prepare =>
    some (`ConcreteSpec.StageInterface.AdmissionInput.prepareWithWork, 2)
  | `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0 =>
    some (`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0Work, 1)
  | `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1 =>
    some (`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork, 1)
  | _ => none

private def rootDependencies (root entry : Name) (arity : Nat)
    (mutation : Option Mutation) : MetaM (Option (List Name)) := do
  let env ← getEnv
  let some (.defnInfo info) := env.find? root | return none
  let replacement ← Compiler.CSimp.replaceConstant? env
    (mkConst root (info.levelParams.map Level.param))
  if (Compiler.getImplementedBy? env root).isSome || replacement.isSome then return none
  lambdaTelescope info.value fun args body => do
    let body ← match mutation.filter (fun item => item.owner == root) with
      | some plant => mutate plant args body
      | none => pure body
    unless body.isAppOfArity `ConcreteSpec.WorkM.finish 2 do return none
    let measured := body.getAppArgs[1]!
    unless measured.isAppOfArity entry arity &&
        measured.getAppArgs == args.extract 0 arity do return none
    return some (← scan measured [])

private partial def containsWorkPair (type : Expr) : MetaM Bool := do
  let reduced ← whnf type
  if reduced.isAppOfArity `Prod 2 then
    if (← whnf reduced.getAppArgs[1]!).isConstOf `Nat then return true
  if reduced.isAppOf `Option || reduced.isAppOf `Except || reduced.isAppOf `Prod then
    return ← reduced.getAppArgs.anyM containsWorkPair
  return false

private def returnsWorkPair (env : Environment) (name : Name) : MetaM Bool := do
  let some (.defnInfo info) := env.find? name | return false
  forallTelescopeReducing info.type fun _ result => containsWorkPair result

-- Cache only local dependency scans. Every root and planted control still
-- walks the graph independently, including caller-sensitive checks.
private abbrev DependencyCache := IO.Ref (NameMap (List Name))

/-- Specification work runs in `WorkM`, whose cost is a field of the action, so a specification
function returning a bare `(value, work)` pair reports work outside the monad. The SSA checker and
zero-sized discovery run in `CheckM`, whose remaining budget is private to `Work`; the budget
wrappers return its `(value, remaining)` result, and the discipline in `scan` covers the rest. -/
private def workPairRule (root : Name) : Bool := (`ConcreteSpec).isPrefixOf root

/-- The roots that run a `CheckM` computation from the SSA work budget: the renaming checks of
`buildSSA` and zero-sized discovery. -/
private def budgetWrapper (name : Name) : Bool :=
  [`Concrete.Memory.SSARenamingCheck.checkRenaming,
   `Concrete.Memory.SSARenamingCheck.checkProducerRenaming,
   `Concrete.SSA.ZSTErasure.candidates].contains name

/-- The budget wrappers that run from the SSA work handed to them rather than from the whole
budget: zero-sized discovery, which the registered SSA passes run from what `buildSSA` left. -/
private def handedWrapper (name : Name) : Bool :=
  [`Concrete.SSA.ZSTErasure.candidates].contains name

/-- The budget of the pinned run: `Profile.maxSSAWork profile`, where `profile` is the wrapper's
own parameter of that name and its only `Profile` parameter, with no structure update. -/
private def wholeBudget (params : Array Expr) (budget : Expr) : MetaM Bool := do
  let budget := budget.consumeMData
  unless budget.isAppOfArity `Concrete.Interfaces.Profile.maxSSAWork 1 do return false
  let profile := budget.appArg!.consumeMData
  let profiles ← params.filterM fun param => do
    return (← whnfR (← inferType param)).isConstOf `Concrete.Interfaces.Profile
  unless profiles.size == 1 && profile == profiles[0]! do return false
  return (← profile.fvarId!.getUserName) == `profile

/-- The budget of a handed run: the wrapper's own parameter `remaining`, its only `Nat`
parameter, unchanged. -/
private def handedBudget (params : Array Expr) (budget : Expr) : MetaM Bool := do
  let budget := budget.consumeMData
  unless budget.isFVar do return false
  let naturals ← params.filterM fun param => do
    return (← whnfR (← inferType param)).isConstOf ``Nat
  unless naturals.size == 1 && budget == naturals[0]! do return false
  return (← budget.fvarId!.getUserName) == `remaining

/-- The dependencies of a budget wrapper audited as a root. Its value, after the parameter
telescope, must be exactly one run of the SSA budget, `CheckM.run check (Profile.maxSSAWork
profile)` with the budget of `wholeBudget`, or for a handed wrapper (`handedWrapper`)
`CheckM.run check remaining` with the budget of `handedBudget`, either as the whole body or as the only discriminant
of the body's `match`. That site is evaluated once and is not under a lambda or `let`, so the
wrapper runs one check from its budget. The check and the match alternatives are scanned
as metered code; every other occurrence of `CheckM.run`, including one in a wrapper of any other
shape, in a closure or in the check itself, is a finding. A wrapper the compiler replaces
(`@[csimp]`) is reported (`SSAMetering.replacedWrapper`): the run that executes is not this one. -/
private def pinnedRun (wrapper : Name) (mutation : Option Mutation) : MetaM (List Name) := do
  let some (.defnInfo info) := (← getEnv).find? wrapper
    | throwError m!"budget wrapper {wrapper} is not a definition"
  if csimpReplaced (← getEnv) wrapper then return [`SSAMetering.replacedWrapper]
  lambdaTelescope info.value fun params body => do
    let body ← match mutation.filter (fun item => item.owner == wrapper) with
      | some plant => mutate plant params body
      | none => pure body
    let body := body.consumeMData
    let pinned (run : Expr) : MetaM Bool := do
      let run := run.consumeMData
      unless run.isAppOfArity (checkM ++ `run) 3 do return false
      if handedWrapper wrapper then handedBudget params run.appArg!
      else wholeBudget params run.appArg!
    if ← pinned body then
      return ← scan body.appFn!.appArg! []
    if let some app ← matchMatcherApp? body then
      if h : app.discrs.size = 1 then
        if ← pinned app.discrs[0] then
          let mut names ← scan (mkConst app.matcherName app.matcherLevels.toList) []
          names ← scan app.discrs[0].consumeMData.appFn!.appArg! names
          for alt in app.alts ++ app.remaining do
            names ← scan alt names
          return names
    scan body []

private partial def traversals (cache : DependencyCache) (names : List Name) (seen : NameSet := {}) (path : List Name := [])
    (workPairs : Bool := false) (mutation : Option Mutation := none) :
    MetaM (NameSet × List (List Name)) := do
  let env ← getEnv
  let mut seen := seen
  let mut findings := []
  for name in names.eraseDups do
    let operation := privateToUserName name
    -- Reject re-encoding and discarded actions at each use, even on a visited edge.
    if [`ConcreteSpec.IndexedContext.keyWork, `ConcreteSpec.IndexedContext.packVar,
        `SSAMetering.discardedAction, `SSAMetering.storedAction, `SSAMetering.budgetRun,
        `SSAMetering.budgetState, `SSAMetering.replacedWrapper].contains operation then
      findings := (name :: path).reverse :: findings
      continue
    -- The pinned run of each budget wrapper is checked and removed by `pinnedRun`; any other
    -- run of a check is a finding.
    if name == checkM ++ `run then
      findings := (name :: path).reverse :: findings
      continue
    -- A per-site allowance is not scanned, so the compiler must run its kernel value or a
    -- reviewed replacement (`allowanceReplacement`): any other `@[csimp]` replacement is a
    -- finding.
    if boundedDependency env (path.head?.getD .anonymous) name ||
        (path.head?.any (fun parent => reviewedRecursion parent name)) then
      if unreviewedReplacement env name then
        findings := (name :: path).reverse :: findings
      continue
    if evaluator name then
      let admitted ← match path.head? with
        | some parent => evaluatesReservedIn parent
        | none => pure false
      unless admitted && !unreviewedReplacement env name do
        findings := (name :: path).reverse :: findings
      continue
    -- Report every path to a forbidden or unclassified operation, so no finding depends on
    -- visit order.
    let workPair ← if workPairs then returnsWorkPair env name else pure false
    if denied name || workPair || recursiveEliminator env name || equalityDictionary env name then
      findings := (name :: path).reverse :: findings
      continue
    let classification ← classify env name
    if classification == .unclassified then
      findings := (name :: path).reverse :: findings
      continue
    if seen.contains name then continue
    seen := seen.insert name
    if classification == .leaf then continue
    let deps ← match if path.isEmpty then measuredEntry name else none with
      | none =>
        if path.isEmpty && budgetWrapper name then pinnedRun name mutation else
        if !(mutation.any fun item => item.owner == operation) then
          if let some deps := (← cache.get).find? name then
            pure deps
          else
            let deps ← dependencies name none
            cache.modify (·.insert name deps)
            pure deps
        else
          dependencies name mutation
      | some (entry, arity) =>
        let some deps ← rootDependencies name entry arity mutation
          | pure [`ConcreteSpec.WorkM.finish]
        pure deps
    let (visited, found) ← traversals cache deps seen (name :: path) workPairs mutation
    seen := visited
    findings := found ++ findings
  return (seen, findings)

private def productionRoots : List Name :=
  let ns := `Concrete.Memory.SSARenamingCheck
  [ns ++ `checkRenaming, ns ++ `checkProducerRenaming,
    `Concrete.SSA.ZSTErasure.candidates,
    `ConcreteSpec.Admission.checkInput,
    `ConcreteSpec.Admission.checkInputWithWork,
    `ConcreteSpec.StageInterface.CoreInput.checkStatic,
    `ConcreteSpec.StageInterface.CoreInput.checkStaticWithWork,
    `ConcreteSpec.StageInterface.AdmissionView.checkPositionsWithWork,
    `ConcreteSpec.NameTrie.indexDeclarationsWork,
    `ConcreteSpec.IndexedContext.lookupPackedWithWork,
    `ConcreteSpec.IndexedContext.bindPackedWithWork,
    `ConcreteSpec.IndexedContext.markPackedWithWork,
    `ConcreteSpec.IndexedContext.snapshotWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextWithWork,
    `ConcreteSpec.StageInterface.AdmissionInput.prepare,
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0,
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1,
    `ConcreteSpec.StageInterface.AdmissionView.renderWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.declaredWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.resolveLocalWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.extendLocalsWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork]

/-- The findings of each root, in order. Every root walks its own closure, so no root hides a
dependency another visited first. -/
private def auditRoots (cache : DependencyCache) (roots : List Name) (mutation : Option Mutation := none) :
    MetaM (List (Name × List (List Name))) := do
  let mut found := []
  for root in roots do
    unless (← getEnv).contains root do
      throwError m!"missing metering audit root {root}"
    let (_, operations) ← traversals cache [root] {} [] (workPairRule root) mutation
    found := (root, operations.reverse) :: found
  return found.reverse

private def audit (cache : DependencyCache) (plant : Option Name) : MetaM Unit := do
  for (root, operations) in ← auditRoots cache (plant.elim productionRoots (fun name => [name])) do
    for operation in operations do
      logError m!"unmetered SSA traversal in {root}: {String.intercalate " → " (operation.drop 1 |>.map toString)}"

/-- The planted operation is reported from `root` through the mutated function, once for each
expected operation, and nothing else is. -/
private def auditMutationAll (cache : DependencyCache) (root : Name) (mutation : Mutation)
    (operations : List Name) : MetaM Unit := do
  let (_, findings) ← traversals cache [root] {} [] (workPairRule root) (some mutation)
  let paths := findings.map (List.map privateToUserName)
  unless paths.length == operations.length && operations.all (fun operation =>
      (paths.filter fun path => path.head? == some root &&
        path.contains mutation.owner && path.getLast? == some operation).length == 1) do
    throwError m!"expected only {operations} from {root} through {mutation.owner} \
      ({repr mutation}), found {paths}"

private def auditMutation (cache : DependencyCache) (root : Name) (mutation : Mutation)
    (operation : Name) : MetaM Unit :=
  auditMutationAll cache root mutation [operation]

/-- A planted operation in a function that an earlier root also reaches is still reported under
`root` when the whole production audit runs. -/
private def auditSharedMutation (cache : DependencyCache) (root : Name) (mutation : Mutation)
    (operation : Name) : MetaM Unit := do
  let found ← auditRoots cache productionRoots (some mutation)
  let paths := ((found.lookup root).getD []).map (List.map privateToUserName)
  unless paths.length == 1 && paths.any (fun path => path.head? == some root &&
      path.contains mutation.owner && path.getLast? == some operation) do
    throwError m!"expected only {operation} from {root} through {mutation.owner}, found {paths}"

/-- A budget wrapper whose compiled code the compiler replaces (`@[csimp]`) is reported, not
pinned: the run that executes would not be the one checked. The replacement is added to a copy
of the environment, as `@[csimp]` on `candidates` would add it. -/
private def auditReplacedWrapper (cache : DependencyCache) : MetaM Unit := do
  let wrapper := `Concrete.SSA.ZSTErasure.candidates
  let entry : Compiler.CSimp.Entry :=
    { fromDeclName := wrapper, toDeclName := ``SSAMetering.Probe.useRunner,
      thmName := `SSAMetering.Probe.replacedWrapper }
  let (_, findings) ← withEnv (Compiler.CSimp.ext.addEntry (← getEnv) entry) do
    traversals cache [wrapper] {} [] (workPairRule wrapper) none
  unless findings == [[wrapper, `SSAMetering.replacedWrapper]] do
    throwError m!"expected only the replaced wrapper {wrapper}, found {findings}"

/-- A per-site allowance (`reviewedRecursion`, here `List.brecOn` under discovery's reviewed
recursions) whose compiled code the compiler replaces (`@[csimp]`) is reported. The replacement
is added to a copy of the environment, as a `@[csimp]` theorem about `List.brecOn` would add it. -/
private def auditReplacedAllowance (cache : DependencyCache) : MetaM Unit := do
  let root := `Concrete.SSA.ZSTErasure.candidates
  let entry : Compiler.CSimp.Entry :=
    { fromDeclName := ``List.brecOn, toDeclName := ``SSAMetering.Probe.useRunner,
      thmName := `SSAMetering.Probe.replacedAllowance }
  let (_, findings) ← withEnv (Compiler.CSimp.ext.addEntry (← getEnv) entry) do
    traversals cache [root] {} [] (workPairRule root) none
  unless !findings.isEmpty && findings.all (·.getLast? == some ``List.brecOn) do
    throwError m!"expected only the replaced allowance List.brecOn from {root}, found {findings}"

/-- The reviewers' reproducers that refunded, refilled or forked the SSA budget while `CheckM`
was a transparent `StateT Nat (Except CheckFailure)`. Each is the body of a check with locals
`site : Occurrence` and `n : Nat`, and must no longer elaborate: `CheckM` has no state or
exception instance, no transparent state-passing view and no public constructor. -/
private def structuralControls : List String := [
  "try chargeCount site n catch _ => pure ()",
  "tryCatch (chargeCount site n) (fun _ => pure ())",
  "tryCatchThe CheckFailure (chargeCount site n) (fun _ => pure ())",
  "MonadExcept.orElse (chargeCount site n) (pure ())",
  "do let _ ← observing (chargeCount site n); pure ()",
  "tryFinally (chargeCount site n) (pure ())",
  "liftWith (m := Id) fun _ => ()",
  "MonadStateOf.set (σ := Nat) 1000000",
  "set (σ := Nat) 1000000",
  "modifyGet (σ := Nat) fun remaining => ((), remaining + n)",
  "match (inferInstance : MonadStateOf Nat CheckM) with | ⟨_, set, _⟩ => set 1000000",
  "(Function.const Nat (.ok ((), 1000000)) : CheckM Unit)",
  "do let _ := Option.map (chargeCount site n) (some 1000000); pure ()",
  "do let _ := Except.map (chargeCount site n) (Except.ok (ε := Unit) 1000000); pure ()",
  "do let _ := SSAMetering.Probe.runFrom (chargeCount site n) 1000000; pure ()",
  "SSAMetering.Probe.forge (· + 1000000)",
  "do let _ := chargeCount site n 1000000; pure ()",
  "fun remaining => .ok ((), remaining + n)",
  "⟨fun remaining => .ok ((), remaining + n)⟩"]

/-- The same check written without a refund elaborates, so a rejection above is due to the
encapsulation and not to the harness. -/
private def structuralPositive : String :=
  "do tick site; chargeCount site n; let _ ← (pure 1000000 : CheckM Nat); pure ()"

/-- Elaborate `source` as a `CheckM Unit` check over `site` and `n`, returning its first error. -/
private def elaborationError (source : String) : TermElabM (Option String) := do
  let stx ← match Parser.runParserCategory (← getEnv) `term source with
    | .ok stx => pure stx
    | .error message => throwError m!"structural control does not parse: {source}: {message}"
  let opened := OpenDecl.simple `Concrete.Memory.SSARenamingCheck [] ::
    OpenDecl.simple `Concrete.Interfaces [] :: (← getOpenDecls)
  withTheReader Core.Context (fun ctx => {ctx with openDecls := opened}) do
  withLocalDeclD `site (mkConst `Concrete.Interfaces.Occurrence) fun _ =>
  withLocalDeclD `n (mkConst ``Nat) fun _ => do
    let saved ← saveState
    let before := (← Core.getMessageLog).toList.length
    let outcome ← try
        Term.withoutErrToSorry do
          let _ ← Term.elabTermEnsuringType stx (mkApp checkMonad (mkConst ``Unit))
          Term.synthesizeSyntheticMVarsNoPostponing
        let logged := (← Core.getMessageLog).toList.drop before |>.filter (·.severity == .error)
        match logged.head? with
        | some message => pure (some (← message.data.toString))
        | none => pure none
      catch failure => pure (some (← failure.toMessageData.toString))
    saved.restore
    return outcome

private def auditStructure : TermElabM Unit := do
  if let some error ← elaborationError structuralPositive then
    throwError m!"structural positive control does not elaborate: {error}"
  for source in structuralControls do
    match ← elaborationError source with
    | none => throwError m!"budget reproducer elaborates as a check: {source}"
    | some error =>
      if ["nknown identifier", "nknown constant", "unknown namespace"].any (error.contains ·) then
        throwError m!"budget reproducer fails for an unrelated reason: {source}: {error}"

private def runAudit (plant : Option Name) : TermElabM Unit :=
  withTheReader Core.Context (fun ctx => {ctx with maxHeartbeats := 0}) do
    let cache ← IO.mkRef {}
    audit cache plant
    if plant.isNone then
      auditStructure
      auditMutation cache `ConcreteSpec.Admission.checkInput
        (.canceledLength `ConcreteSpec.Admission.emitKnownRowsWithWork) `List.length
      auditMutation cache `ConcreteSpec.StageInterface.CoreInput.checkStatic
        (.canceledLength `ConcreteSpec.StageInterface.convertCoreRows) `List.length
      auditMutation cache `ConcreteSpec.StageInterface.CoreInput.checkStatic .reverseCoreRows `List.reverse
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .reverseBody `List.reverse
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .unusedLength `List.length
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .unusedAction `SSAMetering.discardedAction
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .discardedWork `ConcreteSpec.WorkM.result
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .storedAction `SSAMetering.storedAction
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .ignoredAction `SSAMetering.discardedAction
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .discardedCost `ConcreteSpec.WorkM.cost
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .nestedRootFinish `ConcreteSpec.WorkM.finish
      auditMutation cache `ConcreteSpec.Admission.checkInput
        .repackOperand `ConcreteSpec.IndexedContext.packVar
      auditMutation cache `ConcreteSpec.Admission.checkInput .discardedLoopWork `ConcreteSpec.WorkM.result
      auditMutation cache `ConcreteSpec.Admission.checkInput
        .reencodePackedLookup `ConcreteSpec.IndexedContext.keyWork
      auditMutation cache `ConcreteSpec.Admission.checkInput .projectLookupPair `ConcreteSpec.NameTrie.lookup
      auditMutation cache `ConcreteSpec.Admission.checkInput .reverseAccumulator `List.reverse
      auditMutation cache `ConcreteSpec.Admission.checkInput .forcedContext `ConcreteSpec.IndexedContext.snapshot
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .bareNameKey `ConcreteSpec.NameTrie.key
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .finishBodyContext `ConcreteSpec.WorkM.finish
      let discovery := `Concrete.SSA.ZSTErasure.candidates
      auditMutation cache discovery .joinPointTraversal `List.reverse
      auditMutation cache discovery .unusedValue `List.reverse
      auditMutation cache discovery .projectedPair `List.reverse
      auditMutation cache discovery .rawProjection `List.reverse
      auditMutation cache discovery .discardedPure `List.reverse
      auditMutation cache discovery .optionBind `List.reverse
      auditMutation cache discovery .exceptBind `List.reverse
      auditMutation cache discovery .identityBind `List.reverse
      auditMutation cache discovery .optionSeqLeft `List.reverse
      auditMutation cache discovery .nestedRun (checkM ++ `run)
      auditMutation cache discovery .appliedBudget `SSAMetering.budgetRun
      auditMutation cache discovery .forgedBudget `SSAMetering.budgetState
      auditMutation cache discovery .genericRun `SSAMetering.budgetRun
      auditMutation cache discovery .genericForge `SSAMetering.budgetState
      auditMutation cache discovery .checkProjection (checkM ++ `step)
      auditMutation cache discovery .checkCases (checkM ++ `casesOn)
      auditMutation cache discovery .checkConstructor (checkM ++ `mk)
      -- The closed world: loops, opaque and natively implemented constants, unlisted toolchain
      -- definitions and unpaid equality dictionaries reached only through `candidates`.
      auditMutation cache discovery .partialLoop ``SSAMetering.Probe.spin
      auditMutation cache discovery .whileLoop `Lean.Loop.forIn
      auditMutation cache discovery .repeatLoop `Lean.Loop.forIn
      auditMutation cache discovery .unmeteredEquality `List.reverse
      auditMutation cache discovery .unmeteredEqualityRun (checkM ++ `run)
      auditMutation cache discovery .externAllocator ``Array.emptyWithCapacity
      auditMutation cache discovery .unknownDefinition ``Option.isNone
      auditMutation cache discovery .unknownOpaque ``SSAMetering.Probe.unknown
      auditMutation cache discovery .implementedBy ``SSAMetering.Probe.disguised
      auditMutation cache discovery .nameConstruction ``Lean.Name.str
      auditMutation cache discovery .storedCheckAction `SSAMetering.storedAction
      auditMutation cache discovery .instanceArgument `List.reverse
      auditMutation cache discovery .statePure `SSAMetering.budgetState
      auditMutation cache discovery .stateAction `SSAMetering.discardedAction
      -- Discovery's wrapper runs one check from the work handed to it, not a fresh budget; the
      -- producer's renaming check runs one from its own profile's whole budget.
      auditMutation cache discovery .runTwice (checkM ++ `run)
      auditMutation cache discovery .freshBudget (checkM ++ `run)
      auditMutation cache discovery .smuggledRunner (checkM ++ `run)
      auditMutation cache `Concrete.Memory.SSARenamingCheck.checkProducerRenaming .forgedProfile
        (checkM ++ `run)
      auditSharedMutation cache discovery .sharedSuccessors `List.reverse
      -- Specification positions accept only a delayed argument (`delayedArgument`) or one the
      -- compiler drops at a saturated call (`compiledUnused`).
      let probe (name : Name) := Mutation.reaches (`SSAMetering.Probe ++ name)
      auditMutation cache discovery (probe `computedSpec) `List.reverse
      auditMutation cache discovery (probe `runningSpec) (checkM ++ `run)
      auditMutation cache discovery (probe `letSpec) `List.reverse
      auditMutation cache discovery (probe `computedWitness) `List.reverse
      auditMutation cache discovery (probe `computedKey) `List.reverse
      auditMutation cache discovery (probe `partialMap) `List.reverse
      auditMutation cache discovery (probe `letAccepts) `List.reverse
      -- An action held as data, decided by the argument's type (`holdsAction`).
      auditMutation cache discovery (probe `boxedAction) `SSAMetering.storedAction
      auditMutation cache discovery (probe `sigmaAction) `SSAMetering.storedAction
      auditMutation cache discovery (probe `partialCons) `SSAMetering.storedAction
      auditMutation cache discovery (probe `letCons) `SSAMetering.storedAction
      auditMutation cache discovery (probe `heldCheck) `SSAMetering.storedAction
      auditMutation cache discovery (probe `instanceAction) `SSAMetering.storedAction
      -- Held by generic code, decided by the parameter's declared type (`holdsAction`); the first
      -- two are also containers (`actionContainer`), the third isolates the parameter rule.
      auditMutation cache discovery (probe `helperHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `singletonHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `ignoredHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `pureHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `checkPureHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `planPureHeld) `SSAMetering.storedAction
      -- An action among the operands of a delayed partial application (`delayedArgument`).
      auditMutation cache discovery (probe `delayedHeld) `SSAMetering.storedAction
      -- A container of actions built by a map (`actionContainer`).
      auditMutation cache discovery (probe `optionMapHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `exceptMapHeld) `SSAMetering.storedAction
      auditMutation cache discovery (probe `mapRowsHeld) `SSAMetering.storedAction
      -- A strict action dropped on one path (`readsOnEveryPath`).
      auditMutation cache discovery (probe `branchDropped) `SSAMetering.discardedAction
      auditMutation cache discovery (probe `matchDropped) `SSAMetering.discardedAction
      auditMutation cache discovery (probe `parameterDropped) `SSAMetering.discardedAction
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        (.reachesSpec ``SSAMetering.Probe.boxedAction) `SSAMetering.storedAction
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        (.reachesSpec ``SSAMetering.Probe.sigmaAction) `SSAMetering.storedAction
      -- Case analysis and projections of natively represented types (`nativeBacked`).
      auditMutation cache discovery (probe `arrayCases) `Array.casesOn
      auditMutation cache discovery (probe `stringCases) `String.casesOn
      auditMutation cache discovery .nativeProjection `Array.toList
      -- An instance whose compiled code is not its value is not a tree of instances.
      auditMutation cache discovery (probe `replacedInstance) ``SSAMetering.Probe.plainChoice
      -- The code that runs is the code the audit reads: a replaced leaf or wrapper is reported.
      auditMutation cache discovery (probe `replacedLeafUse) ``SSAMetering.Probe.replacedLeaf
      auditReplacedWrapper cache
      auditReplacedAllowance cache

elab "#ssa_metering" : command => liftTermElabM (runAudit none)

elab "#ssa_metering_plant" name:ident : command =>
  liftTermElabM (runAudit (some name.getId))

end SSAMetering

/-!
## The front end's compiled code

The refusal work theorem (`Concrete.Driver.RefusalWork.refusal_work`) bounds the charges of
`Lex.lexStreamWork`, `ParserWork.parserStageWork` and `ElaborationWork.elaborateWork`. The compiler runs
them through four roots (`exits`), each the `Concrete.BoundedWork.run` of a bundle that holds the charged
function and the proof of its bound, so a root runs the computation whose charge is bounded. This part
checks the code the compiler builds from these functions:

1. `auditReplaced`: the Slice 0 driver reaches the three metered roots and none of the definitions they
   replace (`unmetered`); the command line reaches no unmetered scanner. `auditSealedParser`: the sealed
   registry builds a record that holds the sealed parser entry, so that entry's code is in the program;
   the driver reaches it only through `registry`, and no code the driver reaches outside the registry
   reads the record's parser.
2. `auditCharges`: an allow-list on the flow of charge carriers. A charge is a value of type `WorkM α`, or
   of a type other than a class built over the monad `WorkM` (`ExceptT ε WorkM α`). A carrier is a value whose
   type mentions a charge anywhere (`isCarrier`): a charge; a function that takes or gives one, after any
   number of arrows (`Unit → WorkM α`); a type applied to one (`List (WorkM α)`); a type of the project whose
   definition or whose constructors' fields mention one (`Lex.StringSpelling`, `BoundedWork`). A class
   (`Monad WorkM`) is not a carrier. In the code of every function reached from a root, as the compiler
   builds it before it optimizes (`Lean.Compiler.LCNF.toDecl`, which applies `@[csimp]` replacements and
   erases types and proofs), a carrier bound by a `let`, a parameter, a closure or a case may only be
   * returned, or passed to a join point;
   * passed to a listed operation at an argument it runs (`operations`: `bind`'s action and next function, as
     `WorkM.bind` or as the field of `WorkM.instMonad` that `do` notation reaches; `WorkM.attach`'s action;
     the cast `Eq.ndrec_symm`'s `m`; `WorkLoop.run`'s step);
   * passed, in an application that supplies every parameter, to a project function at a parameter whose
     declared type is itself a carrier; that function is audited too (and so is its `@[implemented_by]`
     code);
   * captured by a closure. A charge so captured must be run by the closure on every path of its body, and
     the closure must itself be run (applied, or passed as `bind`'s next function); what the closure's body
     does with any carrier it captures is audited like any other code;
   * the exit's: the charged function given to `BoundedWork.mk` as its `work` (`bundle`), and that bundle
     given to `BoundedWork.run` (`exit`) in a root. The bundle is itself a carrier, so it cannot be taken
     apart or passed anywhere else.
   A charge must be run in one of these ways on every path of its scope. Everything else is refused, each
   with its own diagnostic: a carrier given to a local function (a join point is jumped to, not applied); a
   carrier in a partial application, an application that leaves a function, given as an argument or
   captured by the local function applied; a carrier given to a generic or other non-carrier parameter
   (`α`, `Unit → α`); to a toolchain function (`Function.const`, `id`); to an operation of `WorkM`, of its
   instance or of `Concrete.WorkLoop` that is not listed, or to an argument a listed one does not run (`<$>`;
   `pure`'s argument is data); to a function value; to a constructor, or in a type that holds a carrier
   (`List (WorkM α)`, `Option (Unit → WorkM α)`); a carrier projected or taken apart by a case; a carrier
   parameter of code the audit cannot read (`@[extern]`); a capture by a closure that does not run the
   charge on every path; and a charge not run on some path. A variable whose type the audit does not know is
   taken as a carrier. Reads keep their own reports: a projection of `ConcreteSpec.WorkM`, `WorkM.result`,
   `WorkM.cost`, `WorkM.finish`, a case analysis of a charge, a charge whose total is handed to code as a
   number (`WorkM.thread`), and a `BoundedWork.run` outside the roots. The functions that compose charges
   (`compositionModules`: `ConcreteSpec.Spec.Work` and `Concrete.WorkLoop`) are where the charges are added,
   and are not walked. Lean itself does not refuse these flows: `WorkM`'s fields are public, because the
   sealed `ConcreteSpec/StageInterface.lean` and the specification read them, so hiding them waits for the
   reseal.
3. `auditSteps`: in the same code, every `Concrete.WorkLoop.run` is given a step that is a named function on
   `steps`, or a closure of one parameter that applies such a function to all its arguments, that parameter
   last (`closureStep`), so a new loop must be listed. `auditLoops`: in the optimized code reached from a
   root, every recursive function other than a specialization of `WorkLoop.go` (the code of a
   `WorkLoop.run`) is on `loops`, and every toolchain function is on `constantTime` or called from a reviewed
   `site`; a call made in a specialization of `WorkLoop.go` is the call of the function whose step it runs
   (`loopOwner`).

This is a check of the shape of the code the compiler builds, not a proof that a charge matches the work it
stands for: a step on `steps` or a loop on `loops` that charges less than its code does stays out of its
scope (ISS-0205).

What it does not decide: the other commands' elaboration (the certificate checker's frontend and the Slice
1 passes run `decodeSurface0` and `IntegratedCore.elaborate`); that a step on `steps`, a loop on `loops`, or
a charge counts what its code does, which is read from its definition; that the listed operations run the
charge they are given, which is read from theirs; the cost of a program constant (a declaration without
parameters), which is computed once whatever the source; and calls of a function a root receives as an
argument, of which the roots have none.
-/

namespace FrontEndMetering

open Lean.IR (FnBody)

/-- The source name of a compiled declaration: without the private prefix and the suffixes the
compiler adds (`_redArg`, `_lam_0`, `_boxed`, `_at_….spec_0`, `_closed_0`). -/
def sourceName (name : Name) : Name :=
  (privateToUserName name).components.takeWhile (fun part => !part.toString.startsWith "_")
    |>.foldl (· ++ ·) .anonymous

partial def callees : FnBody → List Name
  | .vdecl _ _ e rest =>
    (match e with | .fap f _ | .pap f _ => [f] | _ => []) ++ callees rest
  | .jdecl _ _ value rest => callees value ++ callees rest
  | .case _ _ _ alternatives => alternatives.toList.flatMap (callees ·.body)
  | body => if body.isTerminal then [] else callees body.body

def calls (env : Environment) (name : Name) : List Name :=
  match Lean.IR.findEnvDecl env name with
  | some (.fdecl (body := body) ..) => callees body
  | _ => []

/-- Declared by the toolchain. A name the compiler added belongs to the declaration it extends. -/
partial def ofToolchain (env : Environment) (name : Name) : Bool :=
  match env.getModuleIdxFor? name with
  | some index => [`Init, `Std, `Lean].contains env.header.moduleNames[index]!.getRoot
  | none => (Lean.IR.findEnvDecl env name).isNone && !name.isAnonymous && ofToolchain env name.getPrefix

def isConstant (env : Environment) (name : Name) : Bool :=
  match Lean.IR.findEnvDecl env name with
  | some decl => decl.params.isEmpty
  | none => false

/-- The compiled names reached from `pending`; the calls of a name that `stop` accepts are not followed. -/
partial def reach (env : Environment) (stop : Name → Bool) (pending : List Name) (seen : NameSet := {}) : NameSet :=
  match pending with
  | [] => seen
  | name :: rest =>
    if seen.contains name then reach env stop rest seen
    else reach env stop ((if stop name then [] else calls env name) ++ rest) (seen.insert name)

/-- What the driver must run. -/
def metered : List Name :=
  [`Concrete.Lex.lexStreamRun, `Concrete.ParserWork.parseRun, `Concrete.ElaborationWork.elaborateRun]

/-- The roots the compiler runs for the front end, the only functions that may leave a charge, at `exit`. -/
def exits : List Name := metered ++ [`Concrete.Lex.lexLosslessRun]

/-- The scanner the proofs read, which no command may run. -/
def unmeteredScanner : List Name :=
  [`lexStream, `lexLossless, `lex, `tokens, `nextToken, `stringBody, `identifier, `scanIdentBody,
    `checkSource].map (`Concrete.Lex ++ ·)

/-- The definitions the proofs read, none of which the Slice 0 driver may run. -/
def unmetered : List Name :=
  unmeteredScanner ++ [`Concrete.ParserWork.parse, `Concrete.ElaborationWork.elaborate,
    `Concrete.IntegratedCore.elaborate, `ConcreteSpec.StageGrammar.decodeSurface0]

def registry : Name := `Concrete.Interfaces.registry
def registryType : Name := `Concrete.Interfaces.Registry

/-- The sealed parser entry and the two walks it makes outside the machine. -/
def sealedParser : List Name :=
  [`Concrete.Interfaces.parserEntry, `ConcreteSpec.StageGrammar.ParserEngine.run,
    `ConcreteSpec.StageInterface.eofFileSpan, `ConcreteSpec.StageInterface.ParserView.validateCoordinates]

/-- The loop of the metered front end (`Concrete.WorkLoop.run`), whose compiled code is a specialization of
`WorkLoop.go` to each step. It adds the charge every step returns and holds the total itself; which loops
run on it is decided by their steps (`steps`, `auditSteps`). -/
def driverLoop : Name := `Concrete.WorkLoop.go

/-- The reviewed steps of the front end's loops of `WorkLoop.run`, each of which charges what it visits. A
`WorkLoop.run` whose step is not on this list, or is not a named function, is reported (`auditSteps`), so
a new loop must be listed here. -/
def steps : List Name :=
  [`lengthStep, `mapStep, `foldlStep, `foldTakeStep, `pushStep, `bytesStep, `decodeChunkStep, `scanIdentStep,
    `textStep, `lookupStep, `digitsStep, `prefixRestStep, `matchStep, `stringStep, `tokensStep,
    `Bridge.entriesStep, `Bridge.retainStep].map (`Concrete.Lex ++ ·) ++
  [`tokensCheckStep, `tablesStep, `positionsStep, `viewStep].map (`Concrete.ParserWork ++ ·) ++
  [`Concrete.ElaborationWork.sumTailStep]

/-- Loops other than `WorkLoop.run` whose own definition counts what they visit: the decoder's functions of
the elaborator, which recurse on the tree through `bind` (the sum tail's through the product its step
decodes), and the sealed parser machine, whose result carries its steps. -/
def loops : List Name :=
  [`decodeExprWork, `decodeAtomWork, `decodeProductWork, `decodeSumTailWork,
    `decodeBodyWork].map (`Concrete.ElaborationWork ++ ·) ++
  [`ConcreteSpec.WorkM.reverseInto, `ConcreteSpec.StageGrammar.parseSymbol, `ConcreteSpec.StageGrammar.parseArgs,
    `ConcreteSpec.StageGrammar.Action.eval]

/-- The function whose code a compiled name runs: its source name, or for the front end's loop specialized
to a step (`WorkLoop.go._at_.F.spec_0`), the function `F` whose step it runs. -/
partial def loopOwner (name : Name) : Name :=
  if sourceName name != driverLoop then sourceName name else
  match (privateToUserName name).components.dropWhile (·.toString != "_at_") with
  | _ :: rest =>
    let inner := privateToUserName (rest.foldl (· ++ ·) .anonymous)
    if sourceName inner == driverLoop then loopOwner inner
    else (inner.components.takeWhile fun part =>
      !part.toString.startsWith "_" && !part.toString.startsWith "spec_").foldl (· ++ ·) .anonymous
  | [] => sourceName name

/-- Toolchain functions that visit no cell of their operands beyond the first. `Array.push` and
`ByteArray.push` write into capacity reserved for every cell. The width of a `Nat` is not counted. -/
def constantTime : List Name :=
  [``Nat.add, ``Nat.sub, ``Nat.mul, ``Nat.decEq, ``Nat.decLt, ``Nat.decLe, ``instDecidableEqNat, ``UInt8.ofNat,
    ``UInt8.toNat, ``Char.ofNat, ``Char.utf8Size, ``List.head?, ``List.instDecidableEqNil, ``Array.size,
    ``Array.getInternal, ``Array.getInternalBorrowed, ``Array.emptyWithCapacity, ``Array.push,
    ``ByteArray.emptyWithCapacity, ``ByteArray.push, ``ByteArray.size, ``String.utf8ByteSize]

/-- Toolchain functions that visit their operand, each with the only functions that may call it and
why the visit is paid there. -/
def sites : List (Name × List Name) :=
  [ -- A chunk of at most four bytes (`decodeStepWork`); the prefix of a radix, at most two scalars.
    (``List.lengthTR, [`Concrete.Lex.decodeLoopWork, `Concrete.Lex.integerFailureWork,
      `Concrete.Lex.digitRunFailureWork]),
    -- The first two scalars of a digit run.
    (`List.takeTR.go, [`Concrete.Lex.digitRunFailureWork]),
    -- The closed suffix spellings, of at most five scalars (`decodeSuffixWork`).
    (``instDecidableEqList, [`Concrete.Lex.decodeSuffix]),
    -- No more than the bytes of the catalog's spelling (`catalogWidth`).
    (``String.decEq, [`Concrete.Lex.lookupLoop]),
    -- The bytes of the piece, paid four times each (`Bridge.pieceBytes`).
    (``String.toUTF8, [`Concrete.Lex.Bridge.retainPiece]),
    -- In `lexLosslessEntryWork`, every byte of the scanned file, paid by its first charge.
    (``ByteArray.data, [`Concrete.Lex.Bridge.retainPiece, `Concrete.Lex.lexLosslessEntryWork]),
    (``ByteArray.extract, [`Concrete.Lex.Bridge.retainPiece]),
    -- Every cell, paid by `toListWork`; the piece's bytes, as above.
    (``Array.toList, [`Concrete.Lex.toListWork, `Concrete.Lex.Bridge.retainPiece]),
    -- The character's bytes and the text's growth, paid by the loop.
    (``String.push, [`Concrete.Lex.textLoop])]

/-- Reports the calls of `forbidden` that `reached` makes. A compiler-made name belongs to its source
name, so a call inside one source function (a lambda, a specialization) is not a call of it. -/
def auditCalls (env : Environment) (reached forbidden : List Name) : CoreM Unit := do
  for caller in reached do
    for callee in calls env caller do
      let callee := sourceName callee
      if forbidden.contains callee && callee != sourceName caller then
        throwError "unmetered front end: {caller} runs {callee}"

/-- Reports code reached from `roots` that runs a definition the metered front end replaces. -/
def auditReplaced (roots replaced : List Name) : CoreM Unit := do
  let env ← getEnv
  let reached := (reach env (ofToolchain env) roots).toList
  for name in metered do
    unless reached.any (sourceName · == name) do
      throwError "unmetered front end: {roots} do not run {name}"
  auditCalls env reached replaced

/-- Field 1 of the registry is its parser: a projection reads it, or a case analysis that uses it. -/
partial def readsParser : Compiler.LCNF.Code .pure → Bool
  | .let decl rest =>
    (match decl.value with
      | .proj typeName index _ _ => typeName == registryType && index == 1
      | .const name .. => name == registryType ++ `parser
      | _ => false) || readsParser rest
  | .fun decl rest _ | .jp decl rest => readsParser decl.value || readsParser rest
  | .cases cases => cases.alts.any fun
    | .alt _ fields code _ =>
      (cases.typeName == registryType && fields[1]?.any (code.dependsOn <| ({} : FVarIdSet).insert ·.fvarId)) ||
        readsParser code
    | .default code => readsParser code
  | _ => false

/-- Reports code reached from `roots` that runs the sealed parser entry. -/
def auditSealedParser (roots : List Name) : CoreM Unit := do
  let env ← getEnv
  let stop name := ofToolchain env name || sourceName name == registry
  let reached := (reach env stop roots).toList.filter (sourceName · != registry)
  auditCalls env reached sealedParser
  for name in reached do
    if let some { value := .code code, .. } := Compiler.LCNF.getDeclCore? env Compiler.LCNF.monoExt name then
      if readsParser code then
        throwError "unmetered front end: {name} reads the registry's parser"

def auditLoops (root : Name) : CoreM Unit := do
  let env ← getEnv
  let stop name := ofToolchain env name || isConstant env name
  for name in (reach env stop [root]).toList do
    if stop name then continue
    -- A specialization of `WorkLoop.go` is the loop of a `WorkLoop.run`, whose step `auditSteps` checks.
    if (reach env stop (calls env name)).contains name && sourceName name != driverLoop &&
        !loops.contains (sourceName name) then
      throwError "unmetered front end: {root} runs the unreviewed loop {sourceName name}"
    let caller := loopOwner name
    for callee in calls env name do
      let callee' := sourceName callee
      if ofToolchain env callee && !constantTime.contains callee' &&
          !sites.any (fun (operation, callers) => operation == callee' && callers.contains caller) then
        throwError "unmetered front end: {caller} calls {callee'}"


/-! ### Charges -/

open Lean.Compiler.LCNF

/-- The charged computation. -/
def workType : Name := `ConcreteSpec.WorkM

/-- The modules of the functions that compose charges: `WorkM`'s, and the loop that keeps a loop's running
total out of its own code. -/
def compositionModules : List Name := [`ConcreteSpec.Spec.Work, `Concrete.WorkLoop]

/-- Where a charge ends: `BoundedWork.run`, which a root gives the bundle (argument 4, `bounded`) that holds
the charged function and its bound. -/
def exit : Name := `Concrete.BoundedWork.run
def exitBundle : Nat := 4

/-- The bundle's constructor, and its charged function (argument 4, `work`, after `α`, `β`, the
specification and the bound). -/
def bundle : Name := `Concrete.BoundedWork.mk
def bundleWork : Nat := 4

/-- The front end's loop, and the argument of it that is the step (`step`, after the types `σ` and `β` and
the measure). -/
def driverRun : Name := `Concrete.WorkLoop.run
def driverStep : Nat := 3

/-- Constants of `WorkM` that take a charge apart or leave it, with the report. -/
def chargeReads : List (Name × String) :=
  [(workType ++ `result, "reads the result of a charge (WorkM.result)"),
   (workType ++ `cost, "reads the cost of a charge (WorkM.cost)"),
   (workType ++ `finish, "leaves a charge (WorkM.finish)"),
   (workType ++ `casesOn, "takes a charge apart (WorkM.casesOn)"),
   (workType ++ `rec, "takes a charge apart (WorkM.rec)"),
   (workType ++ `recOn, "takes a charge apart (WorkM.recOn)"),
   (workType ++ `thread, "hands a charge's total to its code as a number (WorkM.thread)")]

/-- Declared in a module of `roots`. -/
def inModules (env : Environment) (roots : List Name) (name : Name) : Bool :=
  match env.getModuleIdxFor? name with
  | some index => roots.any (·.isPrefixOf env.header.moduleNames[index]!)
  | none => false

/-- A charge: a type `WorkM α`, or a type, other than a class, built over the monad `WorkM` itself (a
transformer such as `ExceptT ε WorkM α`). -/
def isCharge (env : Environment) (type : Expr) : Bool :=
  type.isAppOfArity workType 1 ||
    match type.getAppFn with
    | .const name _ => !isClass env name && type.getAppArgs.any (·.isConstOf workType)
    | _ => false

/-- A charge carrier: a type that mentions a charge anywhere. That is a charge itself; a function that takes
or gives one, after any number of arrows (`Unit → WorkM α`); a type applied to one (`List (WorkM α)`,
`Option (Unit → WorkM α)`); and a type of the project whose definition (an `abbrev` such as
`Lex.StringSpelling`) or whose constructors' fields (`BoundedWork`'s `work`) mention one, followed through
the project's types. A class (`Monad WorkM`) is a dictionary of operations, not a carrier. A type of the
toolchain mentions a charge only through its arguments, since `WorkM` is the project's.

The state remembers the answer for each type asked (`answers`) and for the project's types (`known`). A
search visits each type and each subterm once (`visited`, `subterms`): a type of the project it finds to be
a carrier is remembered at once, and when the search finds none, every type it visited is remembered as not
one. -/
structure CarrierTypes where
  answers : Std.HashMap Expr Bool := {}
  known : Std.HashMap Name Bool := {}
  visited : NameSet := {}
  subterms : Std.HashSet Expr := {}

partial def isCarrierIn (env : Environment) (type : Expr) : StateM CarrierTypes Bool := do
  if let some found := (← get).answers[type]? then return found
  modify ({ · with visited := {}, subterms := {} })
  let found ← go type
  modify fun s => { s with answers := s.answers.insert type found, subterms := {} }
  unless found do
    let visited := (← get).visited
    modify fun s => { s with known := visited.foldl (·.insert · false) s.known }
  return found
where
  go (type : Expr) : StateM CarrierTypes Bool := do
    if isCharge env type then return true
    if (← get).subterms.contains type then return false
    modify fun s => { s with subterms := s.subterms.insert type }
    match type with
    | .forallE _ domain body _ | .lam _ domain body _ => return (← go domain) || (← go body)
    | .letE _ domain value body _ => return (← go domain) || (← go value) || (← go body)
    | .mdata _ inner => go inner
    | .const name _ => unfolds name
    | .app .. => match type.getAppFn with
      | .const name _ =>
        if isClass env name then return false
        if ← type.getAppArgs.anyM go then return true
        unfolds name
      | head => return (← go head) || (← type.getAppArgs.anyM go)
    | _ => return false
  /-- Whether the project's type `name` mentions a charge in its definition or its constructors. -/
  unfolds (name : Name) : StateM CarrierTypes Bool := do
    if isClass env name || inModules env [`Init, `Std, `Lean] name then return false
    let state ← get
    if let some known := state.known[name]? then return known
    if state.visited.contains name then return false
    set { state with visited := state.visited.insert name }
    -- A type, not a proposition: a definition or inductive type whose own type ends in `Type u`.
    let former (type : Expr) := type.getForallBody.isSort && !type.getForallBody.isProp
    let found ← match env.find? name with
      | some (.defnInfo info) => pure (former info.type) <&&> go info.value
      | some (.inductInfo info) => pure (former info.type) <&&> info.ctors.anyM fun ctor => match env.find? ctor with
        | some ctor => go ctor.type
        | none => pure false
      | _ => pure false
    if found then modify fun s => { s with known := s.known.insert name true }
    return found

/-- Whether `type` is a carrier, with no remembered answers. -/
def isCarrier (env : Environment) (type : Expr) : Bool := (isCarrierIn env type |>.run' {}).run

/-- A carrier inside a type other than as the type itself or a function's domain or result (`List (WorkM α)`,
`WorkM (WorkM α)`, `Option (Unit → WorkM α)`, `List StringSpelling`). The monad as an argument
(`ExceptT ε WorkM α`, `Monad WorkM`) is not held. -/
partial def holdsCharge (env : Environment) : Expr → StateM CarrierTypes Bool
  | .forallE _ domain body _ => return (← holdsCharge env domain) || (← holdsCharge env body)
  | type => type.getAppArgs.anyM fun arg => pure !arg.isConstOf workType <&&> isCarrierIn env arg

/-- An operation that a carrier may be passed to, at the arguments it runs (`runs`): its result's charge is
made of the charges of those arguments. `next`, if it has one, is the function among them that it runs on
the result of another, on every path. -/
structure Operation where
  head : Name
  fields : List Name
  runs : List Nat
  next : Option Nat := none

/-- The only operations a carrier may be passed to, each at the arguments it runs: `bind`'s action and next
function, as `WorkM.bind` or as the field of `WorkM`'s monad instance that `do` notation reaches
(`WorkM.instMonad`, then `Monad.toBind`, then `Bind.bind`); `WorkM.attach`'s action, which it keeps and to
whose result it adds its equation; `Eq.ndrec_symm`'s `m` (argument 3), the cast a `match` with an equation
inserts, which returns it unchanged; and `WorkLoop.run`'s step, whose charges it adds (and whose step
`auditSteps` reviews). `pure` holds its argument as data, `WorkM.charge` takes no carrier, and a carrier
passed to any other operation of `WorkM`, of its instance, of `WorkLoop` or of the toolchain, or to another
argument of a listed one, is refused. -/
def operations : List Operation :=
  [{ head := workType ++ `bind, fields := [], runs := [2, 3], next := some 3 },
   { head := workType ++ `instMonad, fields := [`toBind, `bind], runs := [2, 3], next := some 3 },
   { head := workType ++ `attach, fields := [], runs := [1] },
   { head := ``Eq.ndrec_symm, fields := [], runs := [3] },
   { head := driverRun, fields := [], runs := [driverStep] }]

def argUses (x : FVarId) : Arg .pure → Bool
  | .fvar y => y == x
  | _ => false

def valueUses (x : FVarId) : LetValue .pure → Bool
  | .proj _ _ y => y == x
  | .const _ _ args => args.any (argUses x)
  | .fvar f args => f == x || args.any (argUses x)
  | _ => false

def altCode : Alt .pure → Code .pure
  | .alt _ _ code _ => code
  | .default code => code
  | .ctorAlt _ code _ => code

/-- What the local values of a declaration's code are, for the head of an application: a constant applied
to some arguments, followed through projections (an instance's field), or a function the code defines. -/
inductive Head where
  | const (name : Name) (fields : List Name) (args : Array (Arg .pure))
  | local
  | unknown

/-- What a declaration's code does with charges: the first report, and the constants it uses. -/
structure ChargeScan where
  problems : Array String := #[]
  callees : Array Name := #[]
  types : Std.HashMap FVarId Expr := {}
  heads : Std.HashMap FVarId Head := {}
  names : Std.HashMap FVarId Name := {}
  /-- The variables whose type is a carrier (`isCarrier`), and the local functions that capture one. -/
  carriers : FVarIdSet := {}
  capturing : FVarIdSet := {}
  /-- The project's types known to be carriers or not (`isCarrierIn`), kept from one scan to the next. -/
  known : CarrierTypes := {}
  /-- The step given to each `WorkLoop.run`: its function, or none if it is not a named function. -/
  steps : Array (Option Name) := #[]
  /-- The closures that run a named function as a step (`closureStep`), with that function. -/
  closureSteps : Std.HashMap FVarId Name := {}

def ChargeScan.report (scan : ChargeScan) (problem : String) : ChargeScan :=
  { scan with problems := scan.problems.push problem }

/-- The operation of `operations` with this head and these fields. -/
def operationOf (head : Name) (fields : List Name) : Option Operation :=
  operations.find? fun op => op.head == head && op.fields == fields

/-- Whether the argument at `index` of an application whose head is `head` is where a listed operation runs
a function on every path (`bind`'s next action). -/
def runsNext (head : Head) (index : Nat) : Bool :=
  match head with
  | .const name fields before => (operationOf name fields).any (·.next == some (before.size + index))
  | _ => false

/-- The head of a value the code binds, from the heads of the variables before it. -/
def headOf (env : Environment) (heads : Std.HashMap FVarId Head) : LetValue .pure → Head
  | .const name _ args => .const name [] args
  | .proj typeName index y => match heads.getD y .unknown with
    | .const name fields #[] => match (getStructureFields env typeName)[index]? with
      | some field => .const name (fields ++ [field]) #[]
      | none => .unknown
    | _ => .unknown
  | .fvar f args => match heads.getD f .unknown with
    | .const name fields before => .const name fields (before ++ args)
    | head => if args.isEmpty then head else .unknown
  | _ => .unknown

/-- Whether every path of `code` runs the charge `x`: passes it to an operation (which `ChargeScan.code`
allows or reports), returns it, jumps with it, or runs a function that captured it (`carriers`), by
applying it or by passing it as a listed operation's next function (`bind`'s). A closure captures `x` when
its body runs `x`, or runs a function that captured it, on every path of its own; an application that
leaves a function (a partial application) captures its arguments. Defining or passing such a function
elsewhere does not run it. -/
partial def runs (env : Environment) (x : FVarId) (carriers : FVarIdSet) (heads : Std.HashMap FVarId Head)
    (jps : Std.HashMap FVarId (Code .pure)) : Code .pure → Bool
  | .let decl rest =>
    let direct := valueUses x decl.value
    let viaCarrier := match decl.value with
      | .fvar f args =>
        carriers.contains f ||
          (args.toList.zipIdx.any fun (arg, i) => match arg with
            | .fvar c => carriers.contains c && runsNext (heads.getD f .unknown) i
            | _ => false)
      | .const name _ args =>
        args.toList.zipIdx.any fun (arg, i) => match arg with
          | .fvar c => carriers.contains c && runsNext (.const name [] #[]) i
          | _ => false
      | _ => false
    let leavesFunction := decl.type.isForall
    if (direct || viaCarrier) && !leavesFunction then true
    else
      let captures := leavesFunction && (direct || decl.value.dependsOn (carriers.insert x))
      runs env x (if captures then carriers.insert decl.fvarId else carriers)
        (heads.insert decl.fvarId (headOf env heads decl.value)) jps rest
  | .fun decl rest _ =>
    let captures := decl.value.dependsOn (carriers.insert x) && runs env x carriers heads jps decl.value
    runs env x (if captures then carriers.insert decl.fvarId else carriers) (heads.insert decl.fvarId .local)
      jps rest
  | .jp decl rest => runs env x carriers heads (jps.insert decl.fvarId decl.value) rest
  | .jmp jp args => args.any (argUses x) || (jps.get? jp).any (runs env x carriers heads jps)
  | .cases cases => cases.discr == x || cases.alts.all (runs env x carriers heads jps <| altCode ·)
  | .return y => y == x
  | .unreach _ => true

/-- Whether a closure in `code` mentions `x`. -/
partial def captured (x : FVarId) : Code .pure → Bool
  | .let _ rest => captured x rest
  | .fun decl rest _ => decl.value.dependsOn (({} : FVarIdSet).insert x) || captured x rest
  | .jp decl rest => captured x decl.value || captured x rest
  | .cases cases => cases.alts.any (captured x <| altCode ·)
  | _ => false

/-- A variable of the code: its type may hold a charge, and a charge must run on every path. -/
def ChargeScan.bind (env : Environment) (scan : ChargeScan) (x : FVarId) (binder : Name) (type : Expr)
    (scope : Code .pure) : ChargeScan :=
  let ((carrier, held), known) := (do return (← isCarrierIn env type, ← holdsCharge env type)).run scan.known |>.run
  let carriers := if carrier then scan.carriers.insert x else scan.carriers
  let scan := { scan with types := scan.types.insert x type, names := scan.names.insert x binder, carriers, known }
  let scan := if held then scan.report s!"holds a charge as data ({binder} : {type})" else scan
  if !isCharge env type || runs env x {} scan.heads {} scope then scan
  else if captured x scope then
    scan.report s!"captures a charge in a closure that does not run on every path ({binder})"
  else scan.report s!"drops a charge ({binder})"

def ChargeScan.params (env : Environment) (scan : ChargeScan) (params : Array (Param .pure))
    (body : Code .pure) : ChargeScan :=
  params.foldl (init := scan) fun scan param => scan.bind env param.fvarId param.binderName param.type body

/-- The named function a closure of one parameter runs as a step: the constant its body applies to all its
arguments, the closure's parameter last, after the closures it defines for that call's arguments
(`fun s => tokensStep spell fileId s`). -/
partial def closureStep (param : FVarId) : Code .pure → Option Name
  | .fun _ rest _ => closureStep param rest
  | .let decl (.return result) => match decl.value with
    | .const name _ args =>
      if result == decl.fvarId && args.back?.any (argUses param) then some name else none
    | _ => none
  | _ => none

/-- The parameter at `index` of the constant `callee`, as its own type declares it. -/
def declaredParameter (callee : Name) (index : Nat) : MetaM (Option (Name × Expr)) := do
  let some info := (← getEnv).find? callee | return none
  forallTelescopeReducing info.type fun params _ => do
    let some param := params[index]? | return none
    let decl ← param.fvarId!.getDecl
    return some (decl.userName, decl.type)

/-- The report for a carrier passed at argument `index` of a full application of `callee` reached through
`fields` (an instance's field), or none if the flow is allowed: an argument that a listed operation runs;
a parameter that the project function's own type declares a carrier, the function being audited too (if
the carrier is a charge, its scan requires it to run on every path); the exit's bundle, which only the
exit takes (`exitBundle`); and the bundle's charged function (`bundleWork`). -/
def chargePassed (callee : Name) (fields : List Name) (index : Nat) : MetaM (Option String) := do
  let env ← getEnv
  if let some op := operationOf callee fields then
    return if op.runs.contains index then none
      else some s!"hands a charge to an argument {callee} does not run ({index})"
  if !fields.isEmpty then
    return some s!"hands a charge to an operation that is not listed ({callee} {fields})"
  if (callee == exit && index == exitBundle) || (callee == bundle && index == bundleWork) then return none
  if (env.find? callee).any ConstantInfo.isCtor then return some s!"holds a charge as data ({callee})"
  if inModules env [`Init, `Std, `Lean] callee then
    return some s!"hands a charge to a toolchain function ({callee})"
  if inModules env compositionModules callee then
    return some s!"hands a charge to an operation that is not listed ({callee})"
  let declared ← declaredParameter callee index
  if declared.any (isCarrier env ·.2) then return none
  return some s!"hands a charge to a generic parameter ({callee})"

partial def ChargeScan.code (root : Bool) (scan : ChargeScan) : Code .pure → MetaM ChargeScan
  | .let decl rest => do
    let env ← getEnv
    let mut scan := scan.bind env decl.fvarId decl.binderName decl.type rest
    -- A variable of an unknown type is taken as a carrier.
    let charged (args : Array (Arg .pure)) : List Nat :=
      args.toList.zipIdx.filterMap fun (arg, i) => match arg with
        | .fvar y => if scan.carriers.contains y || !scan.types.contains y then some i else none
        | _ => none
    let head := headOf env scan.heads decl.value
    scan := { scan with heads := scan.heads.insert decl.fvarId head }
    -- An application that leaves a function supplies fewer arguments than its head takes.
    let leavesFunction := decl.type.isForall
    match decl.value with
    | .proj typeName index y =>
      if typeName == workType then
        scan := scan.report (if index == 0 then "reads the result of a charge (WorkM.result)"
          else "reads the cost of a charge (WorkM.cost)")
      else if scan.carriers.contains y then
        scan := scan.report s!"takes a charge apart (projection of {scan.names.getD y y.name})"
    | .const callee _ args =>
      scan := { scan with callees := scan.callees.push callee }
      if let some problem := chargeReads.lookup callee then scan := scan.report problem
      if callee == exit && !root then scan := scan.report s!"leaves a charge outside a root ({exit})"
      if callee == driverRun then
        let step := match args[driverStep]? with
          | some (.fvar step) => match scan.heads.getD step .unknown with
            | .const name [] _ => some name
            | .local => scan.closureSteps.get? step
            | _ => none
          | _ => none
        scan := { scan with steps := scan.steps.push step }
      let charged := charged args
      if !charged.isEmpty && leavesFunction then
        scan := scan.report s!"hands a charge to a partial application ({callee})"
      else
        for index in charged do
          if let some problem ← chargePassed callee [] index then scan := scan.report problem
    | .fvar f args =>
      let name := scan.names.getD f f.name
      let charged := charged args
      -- A local function that captures a carrier: another name for it captures it too, and applying it to
      -- part of its arguments is a partial application.
      if scan.capturing.contains f then
        if args.isEmpty then scan := { scan with capturing := scan.capturing.insert decl.fvarId }
        else if charged.isEmpty && leavesFunction then
          scan := scan.report s!"hands a charge to a partial application ({name})"
      match scan.heads.getD f .unknown with
      | .local =>
        -- A local function's parameters are not declared carriers of a constant that is audited.
        if !charged.isEmpty then scan := scan.report s!"hands a charge to a local function ({name})"
      | head =>
        if !charged.isEmpty && leavesFunction then
          scan := scan.report s!"hands a charge to a partial application ({name})"
        else
          for index in charged do
            match head with
            | .const callee fields before =>
              if let some problem ← chargePassed callee fields (before.size + index) then
                scan := scan.report problem
            | _ => scan := scan.report s!"hands a charge to a function value ({name})"
    | _ => pure ()
    scan.code root rest
  | .fun decl rest _ => do
    let env ← getEnv
    let (carrier, known) := (isCarrierIn env decl.type).run scan.known |>.run
    let carriers := if carrier then scan.carriers.insert decl.fvarId else scan.carriers
    let capturing :=
      if decl.value.dependsOn scan.carriers then scan.capturing.insert decl.fvarId else scan.capturing
    let closureSteps := match decl.params with
      | #[param] => match closureStep param.fvarId decl.value with
        | some step => scan.closureSteps.insert decl.fvarId step
        | none => scan.closureSteps
      | _ => scan.closureSteps
    let scan := { scan with
      heads := scan.heads.insert decl.fvarId .local, names := scan.names.insert decl.fvarId decl.binderName,
      types := scan.types.insert decl.fvarId decl.type, carriers, capturing, known, closureSteps }
    let scan ← (scan.params (← getEnv) decl.params decl.value).code root decl.value
    scan.code root rest
  | .jp decl rest => do
    let scan ← (scan.params (← getEnv) decl.params decl.value).code root decl.value
    scan.code root rest
  | .cases cases => do
    let scan := if cases.typeName == workType then scan.report "takes a charge apart (cases on WorkM)"
      else if scan.carriers.contains cases.discr then
        scan.report s!"takes a charge apart (cases on {scan.names.getD cases.discr cases.discr.name})"
      else scan
    let env ← getEnv
    cases.alts.foldlM (init := scan) fun scan alt => match alt with
      | .alt _ params code _ => (scan.params env params code).code root code
      | .default code | .ctorAlt _ code _ => scan.code root code
  | _ => pure scan

/-- The scan of every function reached from `roots`, before the compiler optimizes it, once each: its name and
what its code does with charges. -/
partial def scanReached (roots : List Name) : MetaM (Array (Name × ChargeScan)) := do
  let env ← getEnv
  let mut pending := roots
  let mut seen : NameSet := {}
  let mut scans := #[]
  let mut known := {}
  while true do
    let name :: rest := pending | break
    pending := rest
    if seen.contains name then continue
    seen := seen.insert name
    let decl ← Compiler.LCNF.CompilerM.run (toDecl name)
    let .code code := decl.value | do
      if decl.params.any (isCarrier env ·.type) then
        throwError "unmetered front end: {privateToUserName name} takes a charge into code it has no definition of"
      continue
    let scan ← ({ known } : ChargeScan).params env decl.params code |>.code (exits.contains name) <| code
    known := scan.known
    scans := scans.push (name, { scan with known := {} })
    for callee in scan.callees do
      let callee := (Compiler.isUnsafeRecName? callee).getD callee
      if callee == exit || seen.contains callee || inModules env [`Init, `Std, `Lean] callee ||
          inModules env compositionModules callee then continue
      match Lean.Environment.find? env callee with
      | some (.defnInfo _) | some (.opaqueInfo _) => pending := callee :: pending
      | _ => pure ()
      -- The code that runs in its place is audited too.
      if let some implementation := Compiler.getImplementedBy? env callee then
        pending := implementation :: pending
  return scans

/-- Reports a carrier that the scanned code passes anywhere but a listed flow. -/
def auditCharges (scans : Array (Name × ChargeScan)) : CoreM Unit := do
  for (name, scan) in scans do
    if let some problem := scan.problems[0]? then
      throwError "unmetered front end: {privateToUserName name} {problem}"

/-- Reports a `WorkLoop.run` in the scanned code whose step is not a function on `steps`. -/
def auditSteps (scans : Array (Name × ChargeScan)) : CoreM Unit := do
  for (name, scan) in scans do
    for step in scan.steps do
      match step with
      | some step =>
        unless steps.contains (privateToUserName step) do
          throwError
            "unmetered front end: {privateToUserName name} runs the unreviewed loop {privateToUserName step} (WorkLoop.run)"
      | none =>
        throwError "unmetered front end: {privateToUserName name} runs a loop whose step is not a named function"

/-- The Slice 0 driver: its passes and the functions that run them. -/
def driver : List Name :=
  [`production, `run, `front, `carriers, `uncheckedCore].map (`Concrete.Driver ++ ·)

elab "#front_end_metering" : command => liftCoreM do
  auditReplaced driver unmetered
  auditSealedParser driver
  auditReplaced [`Concrete.Native.DevCli.run] unmeteredScanner
  let scans ← MetaM.run' (scanReached exits)
  auditCharges scans
  auditSteps scans
  exits.forM auditLoops

/-- The driver with one more function. -/
elab "#front_end_driver" name:ident : command => liftCoreM do
  auditReplaced (name.getId :: driver) unmetered
  auditSealedParser (name.getId :: driver)

elab "#front_end_loops" name:ident : command => liftCoreM do
  auditSteps (← MetaM.run' (scanReached [name.getId]))
  auditLoops name.getId

elab "#front_end_charges" name:ident : command => liftCoreM do
  auditCharges (← MetaM.run' (scanReached [name.getId]))

end FrontEndMetering
