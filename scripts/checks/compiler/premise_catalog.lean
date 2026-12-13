import Lean.Elab.Command
import Concrete.Certificate
import Concrete.Evidence.Replay
import Concrete.Premises
import Concrete.Native.Build
import ConcreteChecks.NativeBoundary
import Concrete.NativeImage.Arm64Run
import Concrete.NativeImage.Arm64Fidelity
import Concrete.NativeImage.Arm64Process
import Concrete.Evidence.ReceiptContracts
import ConcreteChecks.TrustReport

open Lean Elab Command Concrete.Premises Concrete.ImageTheorem Concrete.Certificate Concrete.Evidence

example (changed : Nat → System.FilePath → Prop) (destination : System.FilePath)
    (stage : Option (System.FilePath × Nat)) (first last : Nat) :
    P_output_directory_exclusive changed destination stage first last ↔
      let components (path : System.FilePath) :=
        (List.splitOnPTR (· == '/') path.toString.toList).filterMap fun part =>
          if part.isEmpty then none else some (String.ofList part)
      first ≤ last ∧ (∀ owned ∈ stage, first ≤ owned.2 ∧ owned.2 ≤ last) ∧
      ∀ time path, first ≤ time → time ≤ last → changed time path →
        ¬ components path <+: components destination ∧
        ¬ components destination <+: components path ∧
        ∀ owned ∈ stage, owned.2 ≤ time →
          ¬ components path <+: components owned.1 ∧ ¬ components owned.1 <+: components path :=
  Iff.rfl

open Concrete Concrete.Native Concrete.NativePolicy Concrete.Driver Concrete.Native.Publication

example {ε World : Type} {ops : Ops (StateM World) ε} {view : World → Filesystem}
    {active : World → Option System.FilePath → Prop} {created : World → Acquisition} {destination : System.FilePath}
    (laws : Contracts ops view active created destination)
    (occupied invalid : ε) (before : World) (inScope : active before none) :
    let (result, after) := (transaction ops occupied invalid destination).run before
    match result with
    | .published expected =>
      ∃ stage children, view before destination = none ∧ Separate stage destination ∧
        validate expected (entries children) = true ∧ view after destination = some (.directory children) ∧
        (∀ path, Beneath stage path → view after path = none)
    | .refused _ cleanup =>
      view after destination = view before destination ∧
        match cleanup with
        | .unallocated => True
        | .removed stage => Separate stage destination ∧
            (∀ path, Beneath stage path → view after path = none)
        | .failed stage _ => Separate stage destination :=
  transaction_contract laws occupied invalid before inScope

example {World : Type} (execute : {α : Type} → BaseIO α → StateM World α)
    (view : World → Filesystem) (changed : Nat → System.FilePath → Prop) (time : World → Nat) (created : World → Acquisition)
    (p : Policy) (selection : Selection) (original destination : System.FilePath)
    (occupied invalid : Refusal) (before resolved : World) :
    LeanRuntimePublication execute view changed time created p selection original destination
        occupied invalid before resolved ↔
      ((execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved) →
        let ops := (publicationIO p selection).interpret execute
        let acquisition := (acquire ops occupied destination).run.run resolved
        let stage := acquisition.1.toOption.map fun path => (path, (created acquisition.2).time)
        P_output_directory_exclusive changed destination stage (time before)
          (time ((transaction ops occupied invalid destination).run resolved).2) →
        view resolved destination = view before destination ∧
          ∃ active, active resolved none ∧ Contracts ops view active created destination) := by
  rfl

example {World : Type} {execute : {α : Type} → BaseIO α → StateM World α}
    {view : World → Filesystem} {changed : Nat → System.FilePath → Prop} {time : World → Nat} {created : World → Acquisition}
    {p : Policy} {selection : Selection} {original destination : System.FilePath}
    (occupied invalid : Refusal) (before resolved : World)
    (runtime : LeanRuntimePublication execute view changed time created p selection
      original destination occupied invalid before resolved)
    (resolution : (execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved))
    (exclusive : (executionWindow ((publicationIO p selection).interpret execute)
      changed time created occupied invalid destination before resolved).Exclusive destination) :
    let (result, after) :=
      (transaction ((publicationIO p selection).interpret execute) occupied invalid destination).run resolved
    TransactionPost destination (view before) result (view after) :=
  publicationIO_contract occupied invalid before resolved runtime resolution exclusive

private def executeBaseIO {α : Type} (action : BaseIO α) :
    StateM (Void IO.RealWorld) α := fun before =>
  let result := action before
  (result.val, result.state)

example : Nonempty (Void IO.RealWorld) := (Void.nonemptyType IO.RealWorld).property

example (before : Void IO.RealWorld) :
    (executeBaseIO (publicationResult (throw (IO.userError "boom")
      : IO (Except Refusal Empty)))).run before =
        (.error (.internal (toString (IO.userError "boom"))), before) := rfl

example (before : Void IO.RealWorld) :
    (executeBaseIO (publicationResult (pure (.ok ("/output" : System.FilePath))))).run before =
      (.ok ⟨"/output"⟩, before) := rfl

namespace PublicationRuntimeControl

open System

-- Model a resolved, already occupied destination. The interpreter supplies the results
-- of resolution and the occupancy probe, and the transaction refuses before allocation.
private def destination : FilePath := "/output"
private def occupied : Refusal := .toolFailure "destination occupied"
private inductive World where
  | before
  | resolved

private def view (_ : World) : Filesystem := fun path =>
  if path == destination then some (.directory []) else none
private def active (world : World) (stage : Option FilePath) : Prop :=
  world = .resolved ∧ stage = none
private def created (_ : World) : Acquisition := ⟨0, view .resolved⟩

private noncomputable def execute {α : Type} (action : BaseIO α) : StateM World α := by
  classical
  exact fun world =>
    let fallback := ((executeBaseIO action).run (Classical.choice inferRealWorld)).1
    match world with
    | .before =>
      (if path : Except Refusal FilePath = α then cast path (.ok destination) else fallback, .resolved)
    | .resolved =>
      (if flag : Except Refusal Bool = α then cast flag (.ok true) else fallback, .resolved)
where
  inferRealWorld : Nonempty (Void IO.RealWorld) := (Void.nonemptyType IO.RealWorld).property

private noncomputable def ops (p : Policy) (selection : Selection) :=
  (publicationIO p selection).interpret execute

private theorem resolution :
    (execute (publicationResult (resolveDestination destination).run)).run .before =
      (.ok destination, .resolved) := by
  simp [execute, StateT.run]

private theorem laws (p : Policy) (selection : Selection) :
    Contracts (ops p selection) view active created destination := by
  constructor
  · intro stage world inScope
    obtain ⟨rfl, rfl⟩ := inScope
    refine ⟨rfl, fun _ _ => rfl, ?_, ⟨rfl, rfl⟩⟩
    intro present h
    simp [ops, Ops.interpret, execute] at h
    simp [view, h, eq_comm]
  · intro world _ absent
    simp [view] at absent
  all_goals intros
  all_goals rename_i ready
  all_goals have absent := ready.1
  all_goals simp [view] at absent

private theorem probeOccupied (p : Policy) (selection : Selection) :
    ((ops p selection).occupied destination none).run .resolved = (.ok true, .resolved) := by
  simp [ops, Ops.interpret, StateT.run, execute]

private theorem runBind {α β : Type} (action : ExceptT Refusal (StateM World) α)
    (next : α → ExceptT Refusal (StateM World) β) (world : World) :
    ((action >>= next).run).run world =
      (let (result, after) := action.run.run world
       (ExceptT.bindCont next result).run after) := rfl

private theorem exclusive (p : Policy) (selection : Selection) :
    (executionWindow (ops p selection) (fun _ _ => False) (fun _ => 0)
      created occupied occupied destination .before .resolved).Exclusive destination := by
  refine ⟨Nat.le_refl _, ?_, fun _ _ _ _ changed => changed.elim⟩
  have refused : ((acquire (ops p selection) occupied destination).run).run .resolved =
      (.error occupied, .resolved) := by
    rw [acquire, runBind, requireAbsent, runBind]
    have probe : (ExceptT.mk ((ops p selection).occupied destination none)).run.run
        World.resolved = (.ok true, .resolved) := probeOccupied p selection
    rw [probe]
    rfl
  intro owned mem
  simp [executionWindow, refused, Except.toOption] at mem

example (p : Policy) (selection : Selection) :
    let (result, after) := (transaction (ops p selection) occupied occupied destination).run .resolved
    TransactionPost destination (view .before) result (view after) := by
  have runtime : LeanRuntimePublication execute view (fun _ _ => False) (fun _ => 0)
      created p selection destination destination occupied occupied .before .resolved := by
    exact fun _ _ => ⟨rfl, active, ⟨rfl, rfl⟩, laws p selection⟩
  exact publicationIO_contract (execute := @execute) (p := p) (selection := selection)
    occupied occupied World.before World.resolved runtime resolution (exclusive p selection)

-- The same antecedents refute the premise with its consequent replaced by False.
example (p : Policy) (selection : Selection) :
    ¬ ((execute (publicationResult (resolveDestination destination).run)).run .before =
        (.ok destination, .resolved) →
      (executionWindow (ops p selection) (fun _ _ => False) (fun _ => 0)
        created occupied occupied destination .before .resolved).Exclusive destination → False) :=
  fun mutant => mutant resolution (exclusive p selection)

end PublicationRuntimeControl

example {ε World : Type} {ops : Ops (StateM World) ε} {view : World → Filesystem}
    {active : World → Option System.FilePath → Prop} {created : World → Acquisition} {destination stage : System.FilePath}
    (laws : Contracts ops view active created destination) (before : World)
    (ready : Ready view active destination stage before) :
    let (result, after) := (ops.inspect stage).run before
    ∀ actual, result = .ok actual →
      ∃ children, actual = entries children ∧ view after stage = some (.directory children) :=
  laws.enumerationComplete stage before ready

example {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied invalid : ε) (destination : System.FilePath) :
    transaction ops occupied invalid destination = (do
      match ← (acquire ops occupied destination).run with
      | .error primary => return .refused primary
      | .ok stage =>
        match ← (commit ops occupied invalid stage destination).run with
        | .ok inventory => return .published inventory
        | .error primary => return finishRefusal primary stage (← ops.remove stage)) := rfl

namespace PublicationRetryControl

set_option maxRecDepth 4096

open System

private structure World where
  fs : Filesystem
  time : Nat
  created : Acquisition
  stage : Option FilePath

private def destination : FilePath := "/output"
private def candidates : List FilePath := siblingCandidates "/" "output" "build" 42
private def mkdir (path : FilePath) : StateM World (Except IO.Error Unit) := fun before =>
  let time := before.time + 1
  if (before.fs path).isNone then
    (.ok (), ⟨fun entry => if entry = path then some (.directory []) else before.fs entry, time, ⟨time, before.fs⟩, some path⟩)
  else
    (.error (.alreadyExists (some path.toString) 17 ""), {before with time})

private theorem runBind {α β : Type} (action : StateM World α)
    (next : α → StateM World β) (before : World) :
    (action >>= next).run before =
      let (result, after) := action.run before
      (next result).run after := rfl

private theorem mkdir_fresh (paths : List FilePath)
    (separate : ∀ path ∈ paths, Separate path destination) (before : World) :
    let (result, after) := (createFirstSibling mkdir paths).run before
    after.fs destination = before.fs destination ∧
      ∀ stage, result = .ok stage →
        Separate stage destination ∧ after.created.beforeCreate stage = none ∧
          after.fs stage = some (.directory []) ∧ after.stage = some stage := by
  induction paths generalizing before with
  | nil => exact ⟨rfl, fun _ h => nomatch h⟩
  | cons path rest ih =>
    have apart := separate path (by simp)
    have different : destination ≠ path := fun h =>
      apart.1 (h ▸ List.prefix_rfl)
    have remaining := fun entry mem => separate entry (List.mem_cons_of_mem _ mem)
    rw [createFirstSibling, runBind]
    by_cases absent : (before.fs path).isNone = true
    · have effect : (mkdir path).run before = (.ok (),
          ⟨fun entry => if entry = path then some (.directory []) else before.fs entry,
            before.time + 1, ⟨before.time + 1, before.fs⟩, some path⟩) := by
        simp [mkdir, StateT.run, absent]
      rw [effect]
      change (if destination = path then some (.directory []) else before.fs destination) =
        before.fs destination ∧ _
      refine ⟨ite_eq_right different, ?_⟩
      intro stage found
      cases found
      exact ⟨apart, Option.isNone_iff_eq_none.mp absent, ite_eq_left rfl, rfl⟩
    · have effect : (mkdir path).run before =
          (.error (.alreadyExists (some path.toString) 17 ""), {before with time := before.time + 1}) := by
        simp [mkdir, StateT.run, absent]
      rw [effect]
      cases rest with
      | nil => exact ⟨rfl, fun _ h => nomatch h⟩
      | cons next tail => exact ih remaining {before with time := before.time + 1}

private def removeTree (stage : FilePath) (before : World) : World :=
  { before with
    fs := fun path => if (components stage).isPrefixOf (components path) then none else before.fs path
    time := before.time + 1
    stage := none }

private def error : IO.Error := IO.userError "producer refused"

-- Both executions use the production candidate generator and retry the same exclusive mkdir.
-- The producer outcome selects either cleanup or publication.
private def ops (accept : Bool) : Ops (StateM World) IO.Error where
  occupied path _ := fun before => (.ok (before.fs path).isSome, {before with time := before.time + 1})
  allocate _ := createFirstSibling mkdir candidates
  prepare _ := pure (if accept then .ok ⟨(artifactNames []).toList, buildRecords []⟩
    else .error error)
  write stage records := fun before =>
    let children := records.map fun (path, bytes) => (path.toString, Node.file bytes)
    (.ok (), {before with fs := fun path =>
      if path = stage then some (.directory children) else before.fs path})
  inspect stage := fun before =>
    (match before.fs stage with
      | some (.directory children) => .ok (entries children)
      | _ => .error error, before)
  flush _ := fun before => (.ok (), {before with time := before.time + 1})
  rename stage target := fun before =>
    let after := removeTree stage before
    (.ok (), {after with fs := fun path => if path = target then before.fs stage else after.fs path})
  remove stage := fun before => (.ok (), removeTree stage before)

private def active (world : World) (stage : Option FilePath) : Prop :=
  world.stage = stage

private theorem laws (accept : Bool) : Contracts (ops accept) World.fs active World.created destination := by
  constructor
  · intro stage before inScope
    refine ⟨rfl, fun _ _ => rfl, ?_, inScope⟩
    intro present h
    change Except.ok (before.fs destination).isSome = Except.ok present at h
    cases h
    cases before.fs destination <;> simp
  · intro before _ absent
    have separate : ∀ path ∈ candidates, Separate path destination := by
      unfold Separate Beneath
      decide +kernel
    have effect := mkdir_fresh candidates separate before
    refine ⟨effect.1.trans absent, ?_⟩
    intro stage found
    obtain ⟨apart, fresh, created, owned⟩ := effect.2 stage found
    exact ⟨apart, fresh, created, owned⟩
  · intro stage before apart ready
    exact ready
  · intro stage records before apart ready
    refine ⟨?_, ⟨_, ite_eq_left rfl⟩, ready.2.2⟩
    have different : destination ≠ stage := fun h => apart.1 (h ▸ List.prefix_rfl)
    exact (ite_eq_right different).trans ready.1
  · intro stage before ready
    exact ready
  · intro stage before ready actual result
    obtain ⟨children, listing⟩ := ready.2.1
    change (match before.fs stage with
      | some (.directory children) => Except.ok (ε := IO.Error) (entries children)
      | _ => Except.error error) = Except.ok actual at result
    rw [listing] at result
    cases result
    exact ⟨children, rfl, listing⟩
  · intro stage before ready
    exact ⟨rfl, rfl, ready.2.2⟩
  · intro stage before apart ready
    refine ⟨by simp [ops], ?_⟩
    intro path beneath
    have different : path ≠ destination := fun h => apart.1 (h ▸ beneath)
    have inside := List.isPrefixOf_iff_prefix.mpr beneath
    change (if path = destination then before.fs stage else (removeTree stage before).fs path) = none
    simp only [different, ite_false, removeTree, inside, ite_true]
  · intro stage before apart ready
    change (removeTree stage before).fs destination = before.fs destination ∧
      (∀ path, Beneath stage path → (removeTree stage before).fs path ≠ none → before.fs path ≠ none) ∧
      (Except.ok (ε := IO.Error) () = .ok () → ∀ path, Beneath stage path → (removeTree stage before).fs path = none)
    have outside : (components stage).isPrefixOf (components destination) ≠ true :=
      fun inside => apart.1 (List.isPrefixOf_iff_prefix.mp inside)
    refine ⟨ite_eq_right outside, ?_, ?_⟩
    · intro path beneath remains
      have inside := List.isPrefixOf_iff_prefix.mpr beneath
      exact False.elim (remains (ite_eq_left inside))
    · intro _ path beneath
      simp only [removeTree, List.isPrefixOf_iff_prefix.mpr beneath, ite_true]

private def first : FilePath := "/.concrete-build-42-0"
private def next : FilePath := "/.concrete-build-42-1"
private def initial : World := ⟨fun _ => none, 0, ⟨0, fun _ => none⟩, none⟩
private def resolved : World := {initial with time := 1}
-- Resolve the second invocation after the first allocation has left an occupied sibling.
private def stale : World := (((ops false).allocate destination).run resolved).2
private def withStale : World := {stale with time := stale.time + 1, stage := none}

private def window (accept : Bool) (start ready : World) : Window :=
  executionWindow (ops accept) (fun _ _ => False) World.time World.created error error destination start ready

example : (((ops false).allocate destination).run resolved).1.toOption = some first := by decide +kernel
example : (((ops false).allocate destination).run stale).1.toOption = some next := by decide +kernel
example : (window false initial resolved).acquired = some (first, 3) := by decide +kernel

private theorem retryAcquisition (accept : Bool) :
    (window accept stale withStale).acquired = some (next, 6) := by
  cases accept <;> decide +kernel

example : ((window false stale withStale).resolveStart, (window false stale withStale).finish) = (2, 7) := by
  decide +kernel

example (accept : Bool) : (window accept stale withStale).Exclusive destination := by
  refine ⟨?_, ?_, fun _ _ _ _ changed => changed.elim⟩
  · cases accept <;> decide +kernel
  · intro owned mem
    rw [retryAcquisition] at mem
    obtain rfl : owned = (next, 6) := by simpa using mem.symm
    cases accept <;> decide +kernel

private def retryResult := (transaction (ops false) error error destination).run withStale

example : TransactionPost destination withStale.fs retryResult.1 retryResult.2.fs :=
  transaction_contract (laws false) error error withStale rfl

example :
    (match retryResult.1 with
      | .refused _ (.removed stage) => some stage
      | _ => none) = some next ∧
    (retryResult.2.fs first).isSome = true ∧ (retryResult.2.fs next).isNone = true := by
  decide +kernel

private def published := (transaction (ops true) error error destination).run withStale

example : TransactionPost destination withStale.fs published.1 published.2.fs :=
  transaction_contract (laws true) error error withStale rfl

example :
    (match published.1 with
      | .published inventory => inventory
      | .refused .. => []) = ["runtime-premises.txt"] ∧
    (match published.2.fs destination with
      | some (.directory children) => (entries children).map (·.name)
      | _ => []) = ["runtime-premises.txt"] ∧
    (published.2.fs first).isSome = true ∧ (published.2.fs next).isNone = true ∧
    published.2.time = 9 := by
  decide +kernel

end PublicationRetryControl

example (destination : System.FilePath) (label : String) :
    freshSibling destination label = (do
      let parent ← IO.FS.realPath (destination.parent.getD ".")
      let pid ← IO.Process.getPID
      IO.ofExcept (← createFirstSibling (fun path => (IO.FS.createDir path).toBaseIO)
        (siblingCandidates parent (destination.fileName.getD "") label pid))) := rfl

example (p : Policy) (selection : Selection) :
    publicationIO p selection = {
  occupied path _ := publicationResult <| (toolIO "inspect the output directory" (occupiedPath path)).run
  allocate dir := publicationResult <| (toolIO "create the build stage" do
    IO.FS.createDirAll (dir.parent.getD ".")
    freshSibling dir "build").run
  prepare stage := publicationResult <| (do
    let built ← buildSelection p stage selection
    let plans := built.map fun build => (build.backend, build.plan)
    return ⟨(artifactNames plans).toList, buildRecords built⟩
    : ExceptT Refusal IO Publication.Prepared).run
  write stage records := publicationResult <| (toolIO "write the build records" do
    for (path, bytes) in records do
      let name := path.toString
      unless Publication.SafeName name do
        throw (IO.userError s!"invalid publication record name: {repr name}")
      writeNew (stage / path) bytes).run
  inspect stage := publicationResult <| (toolIO "verify the stage inventory" do
    (← stage.readDir).toList.mapM fun entry => do
      return ⟨entry.fileName, (← entry.path.symlinkMetadata).type == .file⟩).run
  flush _ := publicationResult <| (publicationReceipt selection).run
  rename stage dir := publicationResult <| (toolIO "publish the build" (IO.FS.rename stage dir)).run
  remove stage := publicationResult <| (toolIO "remove the build stage" (IO.FS.removeDirAll stage)).run
  } := rfl

example (stage : System.FilePath) (cleanup : Refusal) :
    reportCleanup stage cleanup =
      (liftM <| discard (writeOutput "stderr" IO.getStderr
        s!"cleanup of {stage} also failed: {cleanup.render}\n").run) := rfl

example (selection : Selection) :
    publicationReceipt selection =
      writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n" := rfl

example (p : Policy) (original : System.FilePath) (selection : Selection) :
    buildInto p original selection = buildIntoWith (publicationIO p selection) original := rfl

example (ops : Ops BaseIO Refusal) (original : System.FilePath) :
    buildIntoWith ops original = (do
  let dir ← ExceptT.mk (liftM (publicationResult (resolveDestination original).run))
  let occupied := Refusal.toolFailure (s!"output directory exists: {original}; replacing a published generation " ++
    "is refused; choose an absent output path")
  let invalid := Refusal.toolFailure "verify the stage inventory: unexpected artifact inventory"
  match ← liftM <| Publication.transaction ops occupied invalid dir with
  | .published _ => pure ()
  | .refused primary .unallocated | .refused primary (.removed _) => throw primary
  | .refused primary (.failed stage cleanup) =>
    reportCleanup stage cleanup
    throw primary) := rfl

example {ε : Type} (primary cleanup : ε) (stage : System.FilePath) :
    finishRefusal primary stage (.error cleanup) = .refused primary (.failed stage cleanup) := rfl

example {ε : Type} {ops : Ops (StateM Filesystem) ε} {destination stage : System.FilePath}
    {active : Filesystem → Option System.FilePath → Prop} {created : Filesystem → Acquisition}
    (laws : Contracts ops id active created destination) (before : Filesystem)
    (separated : Separate stage destination) (ready : Ready id active destination stage before)
    (noRename : (ops.rename stage destination).run before = (.ok (), before)) : False := by
  have effect := laws.rename stage before separated ready
  rw [noRename] at effect
  obtain ⟨children, directory⟩ := ready.2.1
  have erased := effect.2 stage (List.prefix_rfl)
  change before stage = none at erased
  change before stage = some (.directory children) at directory
  rw [directory] at erased
  contradiction

private def locationExists (env : Environment) (id : String) : Location → IO Bool
  | .declaration name => pure (env.contains name)
  | .privateDeclaration mod name => do
    -- Lean's declaration index includes private definitions in the defining
    -- module even when the imported elaborator environment hides them.
    -- Use the workspace artifact: dependencies can also have a module named Main.
    let index : System.FilePath := ".lake/build/lib/lean" / (mod.toString.replace "." "/" ++ ".ilean")
    let data ← IO.FS.readFile index
    let declaration := toString (mkPrivateNameCore mod name)
    return ((Json.parse data).bind (·.getObjVal? "decls") |>.bind (·.getObjVal? declaration)).isOk
  | .file path => System.FilePath.pathExists path
  | .external => pure (["P_lean_kernel", "P_lean_compiler", "P_lean_runtime"].contains id)

-- A stack discharge must derive the catalog's proposition from the checked proved-stack
-- replay of the exact image. The catalog owns the conclusion; the checker owns only the
-- evidence. The entire theorem type is compared, so a stronger hypothesis or a weaker
-- conclusion cannot justify a discharge. Intermediate contracts have no discharge here.
private def stackEvidence
    (conclusion : ∀ {Env : Type} {profile : Profile} {reference : TargetReference Env profile.target},
      NativeModels Env profile reference → ByteArray → Prop) : Prop :=
  ∀ {Env : Type} {profile : Profile} {reference : TargetReference Env profile.target}
    {n : NativeModels Env profile reference} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    {read : Digest .evidence → Prop → Prop} {digest : Digest .evidence},
    Checked read digest (ImageClaim.provedStack.proposition n project program exe) → conclusion n exe

-- The same replay proves decoding, which is a different conclusion.
private theorem replayDecodes {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    {exe : ByteArray} {read : Digest .evidence → Prop → Prop} {digest : Digest .evidence}
    (checked : Checked read digest (ImageClaim.provedStack.proposition n project program exe)) :
    ∃ decoded, reference.decode exe = some decoded :=
  checked.1.1

-- A different proposition: adequacy only where the launch is fully ready.
private def readyStackAdequate {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (n : NativeModels Env profile reference)
    (exe : ByteArray) : Prop :=
  ∀ env, LaunchReady n exe env → n.stackAdequate exe env profile.maxImageStackBytes

-- A different proposition: round 3's, whose stack demand the witness chooses (zero satisfies it
-- for every aarch64-linux image).
private def chosenStackAdequate {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (n : NativeModels Env profile reference)
    (exe : ByteArray) : Prop :=
  ∃ stack ≤ profile.maxImageStackBytes, ∀ env, n.launchAdmitted exe env → n.stackAdequate exe env stack

private def dischargeMatches (key : ExternalPremise) (proposition theoremName : Name) :
    CommandElabM Bool := do
  unless key == .imageStack do return false
  let env ← getEnv
  let some (.defnInfo _) := env.find? proposition | return false
  let some (.thmInfo info) := env.find? theoremName | return false
  liftTermElabM <| Meta.isDefEq info.type
    (mkApp (mkConst ``stackEvidence) (mkConst proposition))

open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private def sourceContractWith
    (post : ConcreteSpec.Core.SourcePathSpan.Project → ConcreteSpec.Surface0.Program →
      Concrete.Slice0Core → Prop)
    {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile) : Prop :=
  ∀ {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {prepared core : Concrete.Slice0Core},
    passes.elaborate = Concrete.IntegratedCore.elaborate slice0 →
    Parsed.ElaborationDomain slice0 ast →
    (registry passes).elaborator.run ast = .ok pending →
    (registry passes).eligibility.run pending = .ok prepared →
    (registry passes).typing.run prepared = .ok core →
    ∃ tree program,
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      post ast.source.project program core

private def sourceContract : Prop :=
  ∀ {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile),
    sourceContractWith (fun project program core =>
      let src := ConcreteSpec.Slice0Source.Execution
      let dst := CoreInput.Execution (language := sliceLanguage slice0)
      ProgramSafe src (project, program) ∧
        BehaviorRefinement src dst src.result dst.result (project, program) core) passes

private theorem sourceSafetyOnly {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice0 profile) :
    sourceContractWith (fun project program _ =>
      ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program)) passes := by
  intro ast pending prepared core wiring domain elaborated eligible typed
  obtain ⟨tree, program, shape, decoded, safe, _⟩ :=
    Concrete.registeredSlice0Parsed_refines passes wiring domain elaborated eligible typed
  exact ⟨tree, program, shape, decoded, safe⟩

private def matchesIndependentSourceContract (type : Expr) : MetaM Bool :=
  Meta.withDefault <| Meta.isDefEq type (mkConst ``sourceContract)

private def stageDischargeMatches (proposition theoremName : Name) : MetaM Bool := do
  let env ← getEnv
  let some (.defnInfo contract) := env.find? proposition | return false
  let some (.thmInfo proof) := env.find? theoremName | return false
  Meta.forallTelescope contract.type fun args result => do
    unless result.isProp do return false
    let expected ← Meta.mkForallFVars args (contract.value.beta args)
    Meta.withReducible <| Meta.isDefEq proof.type expected

-- The SSA edge discharge: the behavior conjunct of BuildsSSA on the reference producer, at the
-- SSA carrier it hands on beside the work it left (`SSA … × Nat`).
private def memoryContract : Prop :=
  ∀ {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile),
    passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSAWithWork →
    ∀ memory ssa, memory.HandoffWF (language := sliceLanguage slice) →
      (registry passes).buildSSA.run memory = .ok ssa →
      BehaviorRefinement (Memory.Execution (language := sliceLanguage slice))
        (SSA.Execution (language := sliceLanguage slice))
        (Memory.Execution (language := sliceLanguage slice)).result
        (SSA.Execution (language := sliceLanguage slice)).result memory ssa.1

-- The composed Slice 0 theorem, written against an independently assembled production bundle.
private def checkerPasses (profile : Concrete.Interfaces.Profile) : Passes slice0 profile where
  lex := Concrete.Lex.lexStream
  elaborate := Concrete.IntegratedCore.elaborate slice0
  checkCore := ConcreteSpec.Admission.checkInput
  lowerCore := Concrete.Core.LowerMIR.lowerCore
  lowerUnchecked := Concrete.Core.LowerMIR.lowerUnchecked
  lowerMemory := Concrete.Memory.Validate.lowerMemory
  buildSSA := Concrete.Memory.ReferenceSSA.buildSSAWithWork
  buildBIR := Concrete.BIR.Build.build
  emit := Concrete.Backend.ValidateEmit.emit (language := sliceLanguage slice0)

private def stubEmitPasses (profile : Concrete.Interfaces.Profile) : Passes slice0 profile :=
  { checkerPasses profile with emit := fun _ => .error (.invalidInput ⟨`stub, 1⟩) }

private def sourceToLCBWith (bundle : (profile : Concrete.Interfaces.Profile) → Passes slice0 profile)
    (post : ∀ {profile : Concrete.Interfaces.Profile}, ConcreteSpec.Core.SourcePathSpan.Project →
      ConcreteSpec.Surface0.Program → LCBInput profile → Prop) : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩},
    (Registry.pipeline (bundle ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route).run input =
      .ok output →
    ∃ stream ast tree program,
      (registry (bundle ⟨.lcb, target, maxSlots, maxStack, maxWork⟩)).lexer.run input = .ok stream ∧
      Lexes input stream ∧
      (registry (bundle ⟨.lcb, target, maxSlots, maxStack, maxWork⟩)).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      post input.project program output

private def lcbRefines {profile : Concrete.Interfaces.Profile}
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (output : LCBInput profile) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  let dst := LCBInput.Execution Empty project
  ProgramSafe src (project, program) ∧
    BehaviorRefinement src dst src.result dst.result (project, program) output

private def sourceToLCBContract : Prop := sourceToLCBWith checkerPasses lcbRefines

-- Controls: a safety-only conclusion, an added exhaustion premise, and a stubbed emitter.
private theorem safetyOnlyToLCB :
    sourceToLCBWith checkerPasses (fun project program _ =>
      ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program)) := by
  intro target maxSlots maxStack maxWork route input output ran
  obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, safe, _⟩ :=
    Concrete.Slice0EndToEnd.registered_refines route ran
  exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, safe⟩

private theorem boundedToLCB :
    ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat},
      (∀ memory : Memory (sliceLoweringLanguage slice0) ⟨.lcb, target, maxSlots, maxStack, maxWork⟩,
        Concrete.Memory.ReferenceSSA.NoMemoryResourceExhaustion memory) →
      ∀ (route : Route) {input : Source} {output : LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩},
      (Registry.pipeline (checkerPasses ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route).run input =
        .ok output →
      ∃ stream ast tree program,
        (registry (checkerPasses ⟨.lcb, target, maxSlots, maxStack, maxWork⟩)).lexer.run input =
          .ok stream ∧
        Lexes input stream ∧
        (registry (checkerPasses ⟨.lcb, target, maxSlots, maxStack, maxWork⟩)).parser.run stream =
          .ok ast ∧
        ParsesWith (sliceParser slice0) stream.parserView ast ∧
        cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
        Concrete.Elab.surfaceProgram tree = some program ∧ lcbRefines input.project program output :=
  fun _ route _ _ ran => Concrete.Slice0EndToEnd.registered_refines route ran

-- The image step after the composed theorem, written independently: a build is admitted
-- only through a handoff that consumes the exact registered output and produces the image.
private abbrev imageProfile (profile : Concrete.ImageTheorem.Profile) : Concrete.Interfaces.Profile :=
  ⟨.lcb, profile.target, profile.maxBIRSlots, profile.maxImageStackBytes, profile.maxSSAWork⟩

private def checkerHandoff (profile : Concrete.ImageTheorem.Profile) (tools : NativeTools)
    (resolve : ToolResolver) (output : LCBInput (imageProfile profile))
    (build : RegistryLCBBuild) : Prop :=
  pinnedLCBRevision = some build.revision ∧
  build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity ∧
  (∃ assembly, Concrete.Backend.EmitLCB.assemble output = .ok assembly ∧
    build.bodyAssembly = assembly.toUTF8) ∧
  (∃ pin binary, profile.invocation .runtimeLowering pin ∧ resolve pin = some binary ∧
    tools.runtimeLowering pin binary output.runtimeInput build.runtimeAssembly) ∧
  (∃ pin binary, profile.invocation .bodyAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.bodyAssembly build.bodyObject) ∧
  (∃ pin binary, profile.invocation .runtimeAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.runtimeAssembly build.runtimeObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.bodyObject, build.runtimeObject] build.linkInputs build.image)

private def checkerLCBPremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (imageProfile profile)) (build : RegistryLCBBuild) : Prop :=
  (LeanCompilerBackend.Verified.validateJob (Concrete.Backend.LCB.job output.body) = .ok () →
    lcbPath profile.target = .lcbVerified →
    Concrete.Contracts.Refines (LCBInput.Execution Empty project) n.lcbBodyAssembly output
      (build.bodyAssembly, output.runtimeInput)) ∧
  (LeanCompilerBackend.Verified.validateJob (Concrete.Backend.LCB.job output.body) = .ok () →
    lcbPath profile.target = .lcbCompatibility →
    Concrete.Contracts.Refines (LCBInput.Execution Empty project) n.lcbBodyAssembly output
      (build.bodyAssembly, output.runtimeInput)) ∧
  Concrete.Contracts.Refines n.lcbBodyAssembly n.lcbAssembly
    (build.bodyAssembly, output.runtimeInput) (build.bodyAssembly, build.runtimeAssembly) ∧
  Concrete.Contracts.Refines n.lcbAssembly n.objectOperands
    (build.bodyAssembly, build.runtimeAssembly) [build.bodyObject, build.runtimeObject] ∧
  Concrete.Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]
    build.linkInputs ∧
  ImagePremises n build.linkInputs build.image

private def imageConclusion {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (imageProfile profile)) (image : ByteArray) : Prop :=
  (∀ env, LaunchReady n image env →
    Concrete.Contracts.PrefixSafety (LCBInput.Execution Empty project) n.process output (image, env)) ∧
  (∀ env, RunReady n image env →
    Concrete.Contracts.MaximalRefinement (LCBInput.Execution Empty project) n.process output (image, env)) ∧
  ((∃ o, (LCBInput.Execution Empty project).observes output o) →
    ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o)

-- The registered output of a run of the independently assembled bundle.
private def runOutput {route : Route} {profile : Concrete.ImageTheorem.Profile}
    (run : Concrete.Premises.NativeRun .lcb checkerPasses route profile) :
    LCBInput (imageProfile profile) :=
  run.output

-- The image step is stated over one run of the bundle: every build whose handoff consumes that
-- run's exact output.
private def imageStepContract : Prop :=
  ∀ (route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : Concrete.Premises.NativeRun .lcb checkerPasses route profile)
    {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : RegistryLCBBuild),
    checkerHandoff profile tools resolve (runOutput run) build →
    checkerLCBPremises n run.input.project (runOutput run) build →
    imageConclusion n run.input.project (runOutput run) build.image

-- Controls: the round-1 statement over an independently supplied image (no handoff), and a
-- handoff that consumes a different output than the one the registry produced.
private def unboundImageStep : Prop :=
  ∀ (route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : Concrete.Premises.NativeRun .lcb checkerPasses route profile)
    {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (_tools : NativeTools) (_resolve : ToolResolver)
    (build : RegistryLCBBuild),
    checkerLCBPremises n run.input.project (runOutput run) build →
    imageConclusion n run.input.project (runOutput run) build.image

private def foreignHandoffImageStep : Prop :=
  ∀ (route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : Concrete.Premises.NativeRun .lcb checkerPasses route profile)
    {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : RegistryLCBBuild) (other : LCBInput (imageProfile profile)),
    checkerHandoff profile tools resolve other build →
    checkerLCBPremises n run.input.project (runOutput run) build →
    imageConclusion n run.input.project (runOutput run) build.image

private def matchesContract (type contract : Expr) : MetaM Bool :=
  Meta.withDefault <| Meta.isDefEq type contract

private def commonValidated : List ExternalPremise :=
  [.stackProvision, .launch, .osLiveness, .stderrProgress, .isa, .processFidelity,
    .buildOrchestration, .digestBinding]

private def driverOnly : LoweringPath → List ExternalPremise
  | .llvm => [.llvmPrinter, .llvmModuleWellFormed, .llvmModuleSemantics, .llvmObject]
  | .lcbVerified => [.lcbNative, .runtimeLowering, .assembler]
  | .lcbCompatibility => [.lcbCompatibility, .runtimeLowering, .assembler]

/-! ## Premise status, derived from the receipt contracts

A premise's status on a receipt kind is derived, never chosen: from the kind's contract
(`ReceiptKind.Contract`, `Concrete/Evidence/ReceiptContracts.lean`) and the Lean propositions that
state the premise (`Premise.propositions`). The contract is a conjunction; its proof
(`ReceiptKind.contract`) gives one theorem per conjunct, and each theorem's type must be its
conjunct (`componentFailures`). The hypotheses of a conjunct are the types of its binders at every
positive position: through `∀` and `→`, and through the definitions its conclusion unfolds to,
`∧`, `∃` and `∀` (so the conditions inside a conclusion, such as a launch's readiness or a replay
context's identity, are hypotheses). Their cone is the trust report's fingerprint walk
(`ConcreteChecks.TrustReport.walk` over `node`): every declaration they reach through types, bodies
of definitions and constructors, in every module but Lean's own. A proposition occurs in the cone
if it is in it, or if it is a proof field of a structure in it. Then, per kind: the premise is
discharged by the theorem of the first conjunct that concludes one of its propositions and whose
own hypotheses take none of them; otherwise open if one of its propositions occurs in the
hypotheses of a conjunct, or if no Lean proposition states it; otherwise absent, and its status
must be `not needed` or a retirement by an existing roadmap row. -/

/-- The independent restatement of the source-to-image correspondence an image-validated receipt
certifies, clause by clause (`Premises.SourceImageObservations`): source safety, process safety
from a launch-ready start, every process result is a source result, every process divergence a
source divergence, and a run-ready process observes whenever the source does. -/
private abbrev restatedObservations {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (image : ByteArray) : Prop :=
  Concrete.Interfaces.ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program) ∧
  (∀ env, LaunchReady n image env → ∀ q, n.process.finite (image, env) q →
    n.process.safe (image, env) q) ∧
  (∀ env, RunReady n image env → ∀ q o, n.process.finite (image, env) q →
    n.process.result (image, env) q o →
      ∃ p, ConcreteSpec.Slice0Source.Execution.finite (project, program) p ∧
        ConcreteSpec.Slice0Source.Execution.result (project, program) p o) ∧
  (∀ env, RunReady n image env → ∀ run, n.process.diverges (image, env) run →
    ∃ source, ConcreteSpec.Slice0Source.Execution.diverges (project, program) source) ∧
  ((∃ o, ConcreteSpec.Slice0Source.Execution.observes (project, program) o) →
    ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o)

/-- Control (round 7's probe): the correspondence without its last clause, that a run-ready process
observes whenever the source does. -/
private abbrev weakerObservations {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (image : ByteArray) : Prop :=
  Concrete.Interfaces.ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program) ∧
  (∀ env, LaunchReady n image env → ∀ q, n.process.finite (image, env) q →
    n.process.safe (image, env) q) ∧
  (∀ env, RunReady n image env → ∀ q o, n.process.finite (image, env) q →
    n.process.result (image, env) q o →
      ∃ p, ConcreteSpec.Slice0Source.Execution.finite (project, program) p ∧
        ConcreteSpec.Slice0Source.Execution.result (project, program) p o) ∧
  (∀ env, RunReady n image env → ∀ run, n.process.diverges (image, env) run →
    ∃ source, ConcreteSpec.Slice0Source.Execution.diverges (project, program) source)

/-- The independent restatement of the image-validated receipt contract, over a correspondence
`observes`: every receipt that passes the validated checks with an image-validated binding gives,
for the source program the registered frontend reads from its input, `observes` of the published
executable under the registered reference and policy of its target, with any intermediate views. -/
private abbrev imageValidatedContractWith
    (observes : ∀ {Env : Type} {profile : Concrete.ImageTheorem.Profile}
      {platform : TargetReference Env profile.target}, NativeModels Env profile platform →
      ConcreteSpec.Core.SourcePathSpan.Project → ConcreteSpec.Surface0.Program → ByteArray → Prop) : Prop :=
  ∀ {slice : ConcreteSpec.StageInterface.Slice} {route : Concrete.Interfaces.Route} {ctx : ReplayContext}
    {references : NativeReferenceRegistry} {tools : NativeTools} {format : NoteFormat}
    {input : Concrete.Stages.Input} {manifest : Option ByteArray} {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Concrete.Interfaces.BIR (Concrete.Interfaces.sliceLoweringLanguage slice)
      (RegistryLCBProfile r.certificate.profile)}
    {output : LCBInput (RegistryLCBProfile r.certificate.profile)}
    {build : RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim} {d : Digest .evidence},
    ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe →
    r.binding = .imageValidated claim d →
    ∃ program, SourceProgram input program ∧ ∃ reg, references r.certificate.profile.target = some reg ∧
      ∀ views : NativeModels reg.Env r.certificate.profile reg.reference,
        observes (reg.policy.models views) input.project program exe

/-- The independent restatement of the stack adequacy a proved-stack claim's checked evidence
gives. -/
private abbrev provedStackContract : Prop :=
  ∀ {Env : Type} {profile : Concrete.ImageTheorem.Profile} {reference : TargetReference Env profile.target}
    {n : NativeModels Env profile reference} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray} {read : Digest .evidence → Prop → Prop}
    {digest : Digest .evidence},
    Checked read digest (ImageClaim.provedStack.proposition n project program exe) → ImageStackAdequate n exe

/-- The independent restatement of each image-validated kind's contract; the driver-attested
contract is bound to its registries instead (`registryFailures`). -/
private def restatedContract : ReceiptKind → Option Expr
  | .driverAttested => none
  | .conditionalStack => some (mkApp (mkConst ``imageValidatedContractWith) (mkConst ``restatedObservations))
  | .provedStack => some (mkApp2 (mkConst ``And)
      (mkApp (mkConst ``imageValidatedContractWith) (mkConst ``restatedObservations)) (mkConst ``provedStackContract))

/-- Control (round 7's probe): a kernel-checked theorem of the weakened image-validated contract,
from the real one with its last clause dropped. -/
private theorem weakerSourceImageObservations : imageValidatedContractWith weakerObservations :=
  fun checks validated =>
    let ⟨program, source, reg, found, observations⟩ :=
      ValidatedReceiptChecks.sourceImageObservations checks validated
    ⟨program, source, reg, found, fun views =>
      let ⟨safe, launch, result, diverges, _⟩ := observations views
      ⟨safe, launch, result, diverges⟩⟩

/-- The independent restatement of each premise's propositions, against which
`Premise.propositions` is pinned; a premise not listed has none. -/
private def expectedPropositions : List (String × List Name) :=
  let image (field : Name) := Name.str ``Concrete.ImageTheorem.ImagePremises field.toString
  [("P_print", [``Concrete.Premises.P_registered_print]),
   ("P_llvm_module_wf", [``Concrete.Premises.RegistryLLVMWellFormed]),
   ("P_llvm_module_semantics", [``Concrete.Premises.RegistryLLVMModuleBehaviors]),
   ("P_toolchain[llvm]", [``Concrete.Premises.RegistryLLVMPremises]),
   ("P_lcb_native", [``Concrete.Premises.RegistryLCBPremises]),
   ("P_lcb_compatibility", [``Concrete.Premises.RegistryLCBPremises]),
   ("P_lcb_runtime_lowering", [``Concrete.Premises.RegistryLCBPremises]),
   ("P_assembler", [``Concrete.Premises.RegistryLCBPremises]),
   ("P_link_inputs", [``Concrete.Premises.RegistryLLVMPremises, ``Concrete.Premises.RegistryLCBPremises]),
   ("P_linker", [image `linker]),
   ("P_image_decode", [image `decoder, image `decodedExecution, image `decodedLiveness]),
   ("P_loader", [image `loader]),
   ("P_rt", [image `runtimeSafety, image `runtime]),
   ("P_trap_site", [image `trapRenderingSafety, image `trapRendering]),
   ("P_image_stack", [``Concrete.ImageTheorem.ImageStackAdequate, ``Concrete.ImageTheorem.LaunchReady]),
   ("P_stack_provision", [``Concrete.NativeImage.LinuxEntry.StackProvision, ``Concrete.ImageTheorem.LaunchReady]),
   ("P_launch", [``Concrete.ImageTheorem.LaunchReady]),
   ("P_live", [``Concrete.ImageTheorem.RunReady, image `liveness]),
   ("P_stderr_exit", [``Concrete.ImageTheorem.RunReady, ``Concrete.NativeImage.Arm64Run.StderrReady]),
   ("P_output_directory_exclusive", [``Concrete.Premises.P_output_directory_exclusive]),
   ("P_replay_identity", [``Concrete.Evidence.Replay.IdentityOf])]

/-- The types of the binders of `e` at every positive position, through the definitions its
conclusion unfolds to (`whnf`), `∧`, `∃` and `∀`. Running out of `fuel` is an error, never a
shorter list. -/
private partial def antecedents (fuel : Nat) (e : Expr) : MetaM (Array Expr) :=
  Meta.forallTelescopeReducing e fun xs body => do
    let own ← xs.mapM Meta.inferType
    if fuel == 0 then throwError "premise status: the statement unfolds too deeply"
    let body ← Meta.whnf body
    if body.isAppOfArity ``And 2 then
      return own ++ (← antecedents (fuel - 1) body.appFn!.appArg!) ++ (← antecedents (fuel - 1) body.appArg!)
    else if body.isAppOfArity ``Exists 2 then
      match body.appArg! with
      | .lam n t b bi => Meta.withLocalDecl n bi t fun x => do
          return own.push t ++ (← antecedents (fuel - 1) (b.instantiate1 x))
      | _ => throwError "premise status: an existential without a binder"
    else if body.isForall then return own ++ (← antecedents (fuel - 1) body)
    else return own

/-- One conjunct of a receipt contract: its statement as the contract writes it, and the theorem
the contract's proof gives for it (`Name.anonymous` if that term is no constant). -/
private structure Component where
  statement : Expr
  theoremName : Name

private def kindExpr : ReceiptKind → Expr
  | .driverAttested => mkConst ``ReceiptKind.driverAttested
  | .conditionalStack => mkConst ``ReceiptKind.conditionalStack
  | .provedStack => mkConst ``ReceiptKind.provedStack

/-- The contract of `kind` as its definition states it: `ReceiptKind.Contract kind` reduced to the
kind's contract definition and unfolded once. -/
private def contractOf (kind : ReceiptKind) : MetaM Expr := do
  let named ← Meta.whnfCore (← Meta.unfoldDefinition (mkApp (mkConst ``ReceiptKind.Contract) (kindExpr kind)))
  Meta.unfoldDefinition named

/-- The conjuncts of a right-nested conjunction, unfolding nothing. -/
private partial def conjunctsOf (e : Expr) : List Expr :=
  if e.isAppOfArity ``And 2 then e.appFn!.appArg! :: conjunctsOf e.appArg! else [e]

/-- The components of `kind`'s contract: its conjuncts (`contractOf`, split at `∧`), each paired
with the term the proof of `ReceiptKind.contract` at `kind` gives for it, eta-reduced. -/
private def components (kind : ReceiptKind) : MetaM (List Component) := do
  let .thmInfo info ← getConstInfo ``ReceiptKind.contract | throwError "ReceiptKind.contract is not a theorem"
  let rec pair : List Expr → Expr → MetaM (List Component)
    | [], _ => return []
    | [c], p => return [⟨c, p.eta.constName?.getD .anonymous⟩]
    | c :: cs, p => do
      let p ← Meta.whnfCore p
      unless p.isAppOfArity ``And.intro 4 do throwError "the proof of the {kind.name} contract is not its conjuncts'"
      return ⟨c, p.appFn!.appArg!.eta.constName?.getD .anonymous⟩ :: (← pair cs p.appArg!)
  pair (conjunctsOf (← contractOf kind)) (← Meta.whnf (mkApp info.value (kindExpr kind)))

/-- The statement a conjunct names: the value of the proposition definition it is. -/
private def statementOf (conjunct : Expr) : MetaM (Option Expr) := do
  let some name := conjunct.constName? | return none
  let some (.defnInfo info) := (← getEnv).find? name | return none
  unless info.type.isProp do return none
  return some info.value

/-- The component check: each component's statement is a proposition definition and its theorem is
a theorem whose full type is that statement (`isDefEq`). One message per component that is not. -/
private def componentFailures (kind : ReceiptKind) (cs : List Component) : MetaM (List String) :=
  cs.filterMapM fun c => do
    let some statement ← statementOf c.statement
      | return some s!"{kind.name}: the conjunct {c.statement} is not a proposition definition"
    let some (.thmInfo info) := (← getEnv).find? c.theoremName
      | return some s!"{kind.name}: the proof of {c.statement} is not a theorem"
    if ← Meta.withDefault <| Meta.isDefEq info.type statement then return none
    return some s!"{kind.name}: the type of {c.theoremName} is not {c.statement}"

/-- The registry check: every theorem of the registries the production path consults is the theorem
of a driver-attested conjunct, with the statement its registry gives it where it gives one: the
chain roots, driver theorems and byte roots of `Driver.chains`, the composed theorem and its image
step (`Premises.composed`), and the traced links of both backends (`Native.tracedLinks`). One
message per registry theorem that is not. -/
private def registryFailures (cs : List Component) : List String :=
  let stated := (Driver.chains.flatMap fun c => [(c.root, c.rootStatement), c.driver] ++ c.bytes.toList) ++
    composed.flatMap fun c => [(c.theoremName, c.proposition), (c.imageTheorem, c.imageStatement)]
  let traced := (Native.tracedLinks .lcb ++ Native.tracedLinks .llvm).eraseDups
  (stated.eraseDups.filterMap fun (t, s) =>
    if cs.any fun c => c.theoremName == t && c.statement.constName? == some s then none
    else some s!"{t} with statement {s} is no driver-attested conjunct") ++
  traced.filterMap fun t =>
    if cs.any (·.theoremName == t) then none else some s!"{t} is no driver-attested conjunct"

/-- What the gate reads of one conjunct of a contract: the theorem that proves it, the cone of its
hypotheses, and the head of its conclusion before any unfolding. -/
private structure TheoremUse where
  name : Name
  hypotheses : Std.HashSet Name
  conclusion : Option Name

private def theoremUse (nodeOf : Name → MetaM (Option ConcreteChecks.TrustReport.Node)) (c : Component) :
    MetaM TheoremUse := do
  let some statement ← statementOf c.statement
    | throwError "premise status: the conjunct {c.statement} is not a proposition definition"
  let mut roots : Array Name := #[]
  for type in ← antecedents 64 statement do
    roots := roots ++ (← instantiateMVars type).getUsedConstants
  let (cone, _) ← ConcreteChecks.TrustReport.walk nodeOf roots.toList
  let conclusion ← Meta.forallTelescope statement fun _ body => pure body.getAppFn.constName?
  return ⟨c.theoremName, cone, conclusion⟩

private def occurs (env : Environment) (cone : Std.HashSet Name) (proposition : Name) : Bool :=
  cone.contains proposition || (env.getProjectionStructureName? proposition).any cone.contains

private inductive Derived where
  | taken
  | discharged (theoremName : Name)
  | absent
  deriving BEq

private def derive (env : Environment) (uses : List TheoremUse) (propositions : List Name) : Derived :=
  if propositions.isEmpty then .taken else
  match uses.find? fun u => u.conclusion.any propositions.contains &&
      !propositions.any (occurs env u.hypotheses) with
  | some u => .discharged u.name
  | none => if uses.any fun u => propositions.any (occurs env u.hypotheses) then .taken else .absent

/-- The trust report check: every premise the composed theorem leaves open beyond its conclusion
(`ComposedTheorem.openBeyond`, which the trust report's summary lists) is taken by the
driver-attested contract (`uses`). One message per premise that is not. -/
private def openBeyondFailures (env : Environment) (uses : List TheoremUse) : List String :=
  composed.flatMap fun entry => entry.openBeyond.filterMap fun id =>
    match all.find? (·.id == id) with
    | none => some s!"{entry.id}: {id} is not an active premise"
    | some p => if derive env uses p.propositions == .taken then none
      else some s!"{id} is open beyond {entry.id}, but the driver-attested contract does not take it"

/-- A roadmap row id (`R-` and four digits) with an entry in `ROADMAP.md`. -/
private def roadmapRow (roadmap row : String) : Bool :=
  row.length == 6 && row.startsWith "R-" && (row.drop 2).all Char.isDigit &&
    (roadmap.splitOn s!"id=\"r-{(row.drop 2).toString}\"").length > 1

/-- Whether `n` is a proposition: a definition whose value is one, or a proof field of a structure
(a projection whose type ends in a proposition). -/
private def isProposition (n : Name) : MetaM Bool := do
  let env ← getEnv
  let some info := env.find? n | return false
  Meta.forallTelescopeReducing info.type fun _ result => do
    if env.isProjectionFn n then return (← Meta.inferType result).isProp
    match info with
    | .defnInfo _ => return result.isProp
    | _ => return false

/-- The status check: per premise and receipt kind (in `ReceiptKind.all` order), the status the
catalog gives (`statuses`) is what the contracts' conjuncts give (`uses`). One message per premise
and kind that disagrees, then one per malformed retirement. -/
private def statusFailures (roadmap : String) (env : Environment)
    (uses : ReceiptKind → List TheoremUse) (premises : List (Premise × List Status)) : List String :=
  premises.flatMap fun (p, statuses) =>
    ((ReceiptKind.all.zip statuses).filterMap fun (kind, status) =>
      let derived := derive env (uses kind) p.propositions
      let ok := match status, derived with
        | .open, .taken | .notNeeded, .absent | .retired _, .absent => true
        | .discharged t, .discharged t' => t == t'
        | _, _ => false
      let says := match derived with
        | .taken => "a conjunct of its contract takes it"
        | .discharged t => s!"{t} discharges it"
        | .absent => "no conjunct of its contract takes it"
      if ok then none else some s!"{p.id} is {status.render} on {kind.name} receipts, but {says}") ++
    (if (p.retired.map (·.1)).eraseDups != p.retired.map (·.1) then
      [s!"{p.id} records two retirements on one receipt kind"] else []) ++
    p.retired.filterMap fun (kind, row) =>
      if roadmapRow roadmap row then none
      else some s!"{p.id} is retired on {kind.name} receipts by {row}, not a roadmap row"

/-- The proposition check: each of a premise's propositions is a proposition it locates, and the
list is the independent restatement's. -/
private def propositionFailures (p : Premise) : MetaM (List String) := do
  let mut failures : List String := []
  for n in p.propositions do
    unless p.locations.any (fun | .declaration cited => cited == n | _ => false) do
      failures := failures ++ [s!"{p.id}: proposition {n} is not a located declaration"]
    unless ← isProposition n do
      failures := failures ++ [s!"{p.id}: {n} is not a proposition"]
  unless p.propositions == ((expectedPropositions.lookup p.id).getD []) do
    failures := failures ++ [s!"{p.id}: propositions {p.propositions} are not the gate's restatement"]
  return failures

/-- The rendering check: every line of `text` that begins `premise ID ` for a catalog premise ID is
exactly `premise ID [CLASS] STATUS :: …` with the catalog's class and `Premise.disposition`. One
message per wrongly worded line. -/
private def renderFailures (text : String) : List String :=
  (text.splitOn "\n").filterMap fun line => do
    let rest ← (line.dropPrefix? "premise ").map (·.toString)
    let id ← (rest.splitOn " ").head?
    let p ← all.find? (·.id == id)
    let expected := s!"premise {p.id} [{p.trust.name}] {p.disposition} :: "
    if line.startsWith expected then none
    else some s!"{p.id}: the line '{(line.splitOn " :: ").head?.getD line}' is not '{expected.dropEnd 4}'"

private def sameInventory (actual expected : List ExternalPremise) : Bool :=
  actual.length == expected.length && actual.eraseDups == actual && expected.all actual.contains

example (path : LoweringPath) (claim : ImageClaim) (digest : Digest .evidence) :
    (ImageBinding.imageValidated claim digest).openPremises path = claim.openPremises path := rfl

-- The native vocabulary the restated image step below is written over (`NativeModels`,
-- `ImagePremises`, the launch and run conditions, the profile and tools) is pinned against the
-- independent restatement `ConcreteChecks.NativeBoundary`, so the two sides of these comparisons
-- cannot move together. Silent on success: this script's output is the identifier inventory.
#eval show CommandElabM Unit from liftTermElabM do
  if let .error e ← ConcreteChecks.NativeBoundary.check then throwError e

#eval show CommandElabM Unit from do
  let env ← getEnv
  let .inductInfo info ← getConstInfo ``ExternalPremise | throwError "expected an inductive"
  unless external.length == info.ctors.length && external.eraseDups == external do
    throwError "the catalog must classify each ExternalPremise constructor exactly once"
  let ids := all.map (·.id) ++ discharges.map (·.id) ++ retiredIds
  unless ids.eraseDups == ids do
    throwError "duplicate premise ID"
  let .defnInfo source ← getConstInfo ``P_source_core | throwError "expected P_source_core definition"
  let sourceType ← liftTermElabM <| Meta.forallTelescope source.type fun args _ =>
    Meta.mkForallFVars args (source.value.beta args)
  unless (← liftTermElabM <| matchesIndependentSourceContract sourceType) do
    throwError "P_source_core: expected the independent parse-to-Core safety and refinement contract"
  let safetyOnly ← getConstInfo ``sourceSafetyOnly
  if (← liftTermElabM <| matchesIndependentSourceContract safetyOnly.type) then
    throwError "source contract control accepted safety without behavioral refinement"
  let .defnInfo memory ← getConstInfo ``P_memory_ssa | throwError "expected P_memory_ssa definition"
  let memoryType ← liftTermElabM <| Meta.forallTelescope memory.type fun args _ =>
    Meta.mkForallFVars args (memory.value.beta args)
  unless (← liftTermElabM <| matchesContract memoryType (mkConst ``memoryContract)) do
    throwError "P_memory_ssa: expected the independent wired Memory-to-SSA refinement contract"
  unless (← liftTermElabM <| matchesContract (mkConst ``memoryContract) (mkConst ``sourceContract)) == false do
    throwError "contract control: distinct contracts compared equal"
  let lcbPremises := (external.filter fun key =>
      (image key).paths.contains .lcbVerified || (image key).paths.contains .lcbCompatibility).map
    (fun key => (image key).premise.id) ++ ["P_lean_kernel", "P_lean_compiler", "P_lean_runtime", "P_output_directory_exclusive"]
  unless composed.map (·.id) == ["slice0_source_to_lcb"] do
    throwError "composed theorem inventory: expected exactly slice0_source_to_lcb"
  for entry in composed do
    let some (.defnInfo proposition) := env.find? entry.proposition
      | throwError "{entry.id}: {entry.proposition} is not a definition"
    unless (← liftTermElabM <| matchesContract proposition.value (mkConst ``sourceToLCBContract)) do
      throwError "{entry.id}: expected the independent source-to-LCB contract"
    unless (← liftTermElabM <| stageDischargeMatches entry.proposition entry.theoremName) do
      throwError "{entry.id}: {entry.theoremName} does not establish {entry.proposition}"
    unless entry.openBeyond == lcbPremises do
      throwError "{entry.id}: open premises must be exactly the catalog's LCB-path, Lean and publication premises"
    for id in entry.openBeyond do
      unless all.any (·.id == id) do
        throwError "{entry.id}: {id} is not an active premise"
    let some (.defnInfo step) := env.find? entry.imageStatement
      | throwError "{entry.id}: {entry.imageStatement} is not a definition"
    if entry.image.isEmpty then
      throwError "{entry.id}: missing description of the image step"
    unless (← liftTermElabM <| matchesContract step.value (mkConst ``imageStepContract)) do
      throwError "{entry.id}: {entry.imageStatement} must be the registry image step with the exact output-to-image handoff"
    unless (← liftTermElabM <| stageDischargeMatches entry.imageStatement entry.imageTheorem) do
      throwError "{entry.id}: {entry.imageTheorem} does not establish {entry.imageStatement}"
  for control in [``unboundImageStep, ``foreignHandoffImageStep] do
    if (← liftTermElabM <| matchesContract (mkConst control) (mkConst ``imageStepContract)) then
      throwError "image step contract accepted control {control}"
  if (← liftTermElabM <| stageDischargeMatches ``Concrete.Premises.Slice0LCBImage
      ``Concrete.Slice0EndToEnd.registered_refines) then
    throwError "image step control accepted the source-to-LCB theorem as its proof"
  for control in [``safetyOnlyToLCB, ``boundedToLCB] do
    let .thmInfo info ← getConstInfo control | throwError "expected control theorem"
    if (← liftTermElabM <| matchesContract info.type (mkConst ``sourceToLCBContract)) then
      throwError "source-to-LCB contract accepted control {control}"
  if (← liftTermElabM <| matchesContract (mkConst ``sourceToLCBContract)
      (mkApp2 (mkConst ``sourceToLCBWith) (mkConst ``stubEmitPasses) (mkConst ``lcbRefines))) then
    throwError "source-to-LCB contract accepted a stubbed emitter bundle"
  for entry in discharges do
    unless (← liftTermElabM <| stageDischargeMatches entry.proposition entry.theoremName) do
      throwError "{entry.id}: {entry.theoremName} does not establish {entry.proposition}"
  if (← liftTermElabM <| stageDischargeMatches ``P_source_core
      ``Concrete.registeredSlice0Frontend_refines) then
    throwError "discharge control accepted refinement starting after elaboration"
  let [publication] := all.filter (·.id == "P_output_directory_exclusive")
    | throwError "expected exactly one output-directory exclusivity premise"
  unless publication.trust == .environment && publication.locations.map Location.render ==
      ["Concrete.Premises.P_output_directory_exclusive", "Concrete.Native.Publication.publishNew",
       "Concrete.Native.Publication.commit", "Concrete.Native.Publication.transaction",
       "Concrete.Native.Publication.Contracts", "Concrete.Native.Publication.commit_contract",
       "Concrete.Native.Publication.transaction_contract", "Concrete.Native.buildSelection",
       "Concrete.Native.publicationIO", "Concrete.Native.LeanRuntimePublication",
       "Concrete.Native.publicationIO_contract", "Concrete.Native.buildInto"] do
    throwError "wrong output-directory exclusivity contract or citations"
  let [orchestration] := all.filter (·.id == "P_build_orchestration")
    | throwError "expected exactly one build orchestration premise"
  unless orchestration.trust == .implementation && orchestration.locations.map Location.render ==
      ["Concrete.Native.run", "Concrete.Native.buildSelection", "Concrete.Native.Publication.publishNew",
       "Concrete.NativePolicy.verifyFiles", "Concrete.ImageTheorem.ToolResolver",
       "Concrete.NativePolicy.AuthorizedJob.start", "Concrete.NativePolicy.AuthorizedJob.spawnArgs_dispatch",
       "Concrete.Native.run_spawns_authorized"] &&
      orchestration.statement == "the Lean runner records the actual native invocations and bytes; accepted traces establish the exact build handoffs (Concrete.Native.llvm_handoffs, Concrete.Native.lcb_handoffs); every child-process start by either pinned CLI, including at startup, dispatches an exact policy-authorized job through Concrete.NativePolicy.AuthorizedJob.start. The audit checks for accidental process creation and dynamic loading by exhaustively scanning linked project and dependency modules and their initializer records. It follows sysroot IR from references and trusts startup code in the sysroot archives. The linked binary and adversarial repository code are outside the audit evidence. Pin reads assume store paths are not replaced during the build. Replacement or a stalled filesystem can make the sweep wait. Acceptance still requires the digest of the bytes read to match the pin." do
    throwError "wrong build orchestration confinement statement or citations"
  let [leanCompiler] := all.filter (·.id == "P_lean_compiler")
    | throwError "expected exactly one Lean compiler premise"
  unless leanCompiler.trust == .toolchain && leanCompiler.locations.map Location.render == ["external"] &&
      leanCompiler.statement == "the pinned Lean compiler, its C emitter, headers, prebuilt sysroot archives, C compiler and linker faithfully build the concrete executable without introducing unmodeled process creation or dynamic loading; and the front-end fallback ban's one exception (ConcreteChecks.FrontendFallback.sealedAccesses, a finding for the next reseal): the one Array.get!InternalBorrowed call in each compiled declaration it pins by SHA-256 is the sealed table verifier's groups[a]! in factChecks or groups[n]! in Layout.cellChecks, whose indices Concrete.Driver.factChecks_bound and cellChecks_bound prove in bounds" do
    throwError "wrong Lean compiler process and loading statement or citations"
  let [leanRuntime] := all.filter (·.id == "P_lean_runtime")
    | throwError "expected exactly one Lean runtime premise"
  unless leanRuntime.trust == .environment && leanRuntime.locations.map Location.render ==
      ["external", "Concrete.Native.LeanRuntimePublication",
       "Concrete.Native.publicationIO_contract", "Concrete.Driver.BuildBytes.loadCli_reads"] &&
      leanRuntime.statement == "the Lean runtime faithfully runs concrete, including executing IO.Process.output with AuthorizedJob.spawnArgs without unmodeled process creation or dynamic loading in startup or runtime libraries, the publication filesystem and stream effects in LeanRuntimePublication, complete successful readDir enumeration, and the input reads of concrete build: the SOURCE argument reaches Lean as the String whose UTF-8 encoding is the argument's bytes, and the canonical-path check, Concrete.Driver.Project.readManifest and IO.FS.readBinFile return the place and the current bytes of Concrete.toml (or its absence) and of the source file, unchanged between the reads (Concrete.Driver.BuildBytes.loadCli_reads takes only what the three reads returned as hypotheses; that those are the argument's and the files' bytes is this premise)" do
    throwError "wrong Lean runtime process, loading and publication statement or citations"
  let [replayIdentity] := all.filter (·.id == "P_replay_identity")
    | throwError "expected exactly one replay identity premise"
  unless replayIdentity.trust == .environment && replayIdentity.locations.map Location.render ==
      ["Concrete.Evidence.Replay.IdentityOf", "Concrete.Evidence.Replay.sound",
        "Concrete.Evidence.Replay.soundLLVM", "Concrete.Evidence.Replay.soundRefusal"] do
    throwError "wrong replay identity premise citations"
  for p in all do
    if p.locations.isEmpty then
      throwError "{p.id}: missing boundary citation"
    for location in p.locations do
      unless ← locationExists env p.id location do
        throwError "{p.id}: unresolved citation {location.render}"
  for location in [Location.declaration `Concrete.ImageTheorem.ImagePremises.missing,
      .privateDeclaration `Main `missing, .privateDeclaration `Concrete.Premises `buildNative] do
    if ← locationExists env (image .loader).premise.id location then
      throwError "catalog location control accepted {location.render}"
  if ← locationExists env (image .loader).premise.id .external then
    throwError "external citation control accepted a runtime environment premise"
  unless runtimePremises.map Premise.id ==
      ([.stackProvision, .launch, .osLiveness, .stderrProgress, .isa, .processFidelity] :
        List ExternalPremise).map
        (fun key => (image key).premise.id) do
    throwError "wrong runtime receipt premise inventory"
  -- Each receipt kind's contract: each conjunct proved by a theorem of exactly that type; the
  -- image-validated contracts are their independent restatements; the driver-attested contract
  -- covers every theorem of the registries the production path consults.
  let contract ← ReceiptKind.all.mapM fun kind => do return (kind, ← liftTermElabM <| components kind)
  let componentsOf (kind : ReceiptKind) : List Component := (contract.lookup kind).getD []
  for kind in ReceiptKind.all do
    let failures ← liftTermElabM <| componentFailures kind (componentsOf kind)
    unless failures.isEmpty do throwError "receipt contract: {failures}"
    if let some restated := restatedContract kind then
      unless ← liftTermElabM (do matchesContract (← contractOf kind) restated) do
        throwError "receipt contract: the {kind.name} contract is not the gate's restatement"
  let registry := registryFailures (componentsOf .driverAttested)
  unless registry.isEmpty do throwError "receipt contract: {registry}"
  for p in all do
    let failures ← liftTermElabM <| propositionFailures p
    unless failures.isEmpty do throwError "premise propositions: {failures}"
  let roadmap ← IO.FS.readFile "ROADMAP.md"
  let nodes ← IO.mkRef ({} : Std.HashMap Name (Option ConcreteChecks.TrustReport.Node))
  let nodeOf (n : Name) : MetaM (Option ConcreteChecks.TrustReport.Node) := do
    if let some v := (← nodes.get)[n]? then return v
    let v ← ConcreteChecks.TrustReport.node ConcreteChecks.TrustReport.subjects ConcreteChecks.TrustReport.envDecl n
    nodes.modify (·.insert n v)
    return v
  let usesOf (cs : ReceiptKind → List Component) : CommandElabM (ReceiptKind → List TheoremUse) := do
    let read ← ReceiptKind.all.mapM fun kind => do
      return (kind, ← liftTermElabM <| (cs kind).mapM fun c => (theoremUse nodeOf c : MetaM TheoremUse))
    return fun kind => (read.lookup kind).getD []
  let uses ← usesOf componentsOf
  let catalog := all.map fun p => (p, ReceiptKind.all.map p.status)
  let failures := statusFailures roadmap env uses catalog
  unless failures.isEmpty do throwError "premise status: {failures}"
  -- The premises the trust report's summary lists as open beyond the composed theorem are open on
  -- driver-attested receipts.
  let beyond := openBeyondFailures env (uses .driverAttested)
  unless beyond.isEmpty do throwError "premise status: {beyond}"
  -- The receipt inventories are the image premises open on each kind.
  for path in [LoweringPath.llvm, .lcbVerified, .lcbCompatibility] do
    let openOn (kind : ReceiptKind) := path.premises.filter fun key => (image key).premise.status kind == .open
    unless ImageBinding.openPremises path .driverAttested == openOn .driverAttested &&
        ImageClaim.conditionalStack.openPremises path == openOn .conditionalStack &&
        ImageClaim.provedStack.openPremises path == openOn .provedStack do
      throwError "a receipt inventory is not the image premises open on its kind"
  -- Controls, each changing one status, proposition list or theorem list of the production catalog
  -- and failing for exactly that premise and kind (or passing where the theorems allow it).
  let setStatus (id : String) (kind : ReceiptKind) (status : Status) : List (Premise × List Status) :=
    catalog.map fun (p, statuses) => if p.id == id then
      (p, (ReceiptKind.all.zip statuses).map fun (k, s) => if k == kind then status else s) else (p, statuses)
  let expectOne (what : String) (catalog : List (Premise × List Status)) (id : String) (kind : ReceiptKind)
      (uses : ReceiptKind → List TheoremUse := uses) : CommandElabM Unit := do
    let failures := statusFailures roadmap env uses catalog
    unless failures.length == 1 && failures.all (·.startsWith s!"{id} is ") &&
        failures.all (fun f => (f.splitOn s!" on {kind.name} receipts, but ").length == 2) do
      throwError "status control ({what}) gave {failures}"
  -- Round 6's probes: `P_replay_identity` retired on driver-attested receipts, whose replay
  -- soundness theorems take `IdentityOf`; and an unrelated theorem as a discharge.
  expectOne "P_replay_identity retired on driver-attested receipts"
    (setStatus "P_replay_identity" .driverAttested (.retired "R-0743")) "P_replay_identity" .driverAttested
  expectOne "P_linker discharged by Nat.zero_le"
    (setStatus "P_linker" .provedStack (.discharged ``Nat.zero_le)) "P_linker" .provedStack
  expectOne "P_linker discharged by the stack theorem, which concludes another proposition"
    (setStatus "P_linker" .provedStack (.discharged ``ImageClaim.checkedStackAdequate)) "P_linker" .provedStack
  expectOne "P_image_stack discharged by Nat.zero_le"
    (setStatus "P_image_stack" .provedStack (.discharged ``Nat.zero_le)) "P_image_stack" .provedStack
  expectOne "P_image_stack not needed on proved-stack receipts, where the stack theorem discharges it"
    (setStatus "P_image_stack" .provedStack .notNeeded) "P_image_stack" .provedStack
  -- `P_loader` retired where a conjunct takes it (driver-attested: `Slice0LCBImage`, proved by
  -- `registered_lcb_image`, takes `ImagePremises`); `P_isa`, which no Lean proposition states,
  -- retired on any kind.
  expectOne "P_loader retired on driver-attested receipts"
    (setStatus "P_loader" .driverAttested (.retired "R-0754")) "P_loader" .driverAttested
  for kind in ReceiptKind.all do
    expectOne s!"P_isa retired on {kind.name} receipts" (setStatus "P_isa" kind (.retired "R-0746")) "P_isa" kind
  expectOne "P_lcb_native not needed on driver-attested receipts"
    (setStatus "P_lcb_native" .driverAttested .notNeeded) "P_lcb_native" .driverAttested
  -- Premises no conjunct of the kind's contract takes may be retired by an existing row: `P_linker`
  -- and `P_loader` on image-validated receipts. A row with prose, or without a roadmap entry, fails.
  for (id, kind) in [("P_linker", ReceiptKind.provedStack), ("P_loader", .conditionalStack)] do
    unless (statusFailures roadmap env uses (setStatus id kind (.retired "R-0754"))).isEmpty do
      throwError "status control: retiring {id} on {kind.name} receipts, which no conjunct of that kind's contract takes, was refused"
  for row in ["R-0754 (aarch64-linux)", "R-0000"] do
    let retired := catalog.map fun (p, statuses) =>
      if p.id == "P_linker" then ({ p with retired := [(.provedStack, row)] }, statuses) else (p, statuses)
    unless (statusFailures roadmap env uses retired) ==
        [s!"P_linker is retired on proved-stack image-validated receipts by {row}, not a roadmap row"] do
      throwError "status control: a retirement by {row} was accepted"
  -- The derivation reads the contract: without the replay soundness conjuncts, `IdentityOf` occurs
  -- in no driver-attested hypothesis, and `P_replay_identity`'s open status there fails.
  let without (drop : Name → Bool) : CommandElabM (ReceiptKind → List TheoremUse) :=
    usesOf fun kind => if kind == .driverAttested then
      (componentsOf kind).filter (fun c => !drop c.theoremName) else componentsOf kind
  expectOne "the driver-attested contract without replay soundness" catalog "P_replay_identity" .driverAttested
    (← without fun n => n == ``Concrete.Evidence.Replay.sound || n == ``Concrete.Evidence.Replay.soundLLVM ||
      n == ``Concrete.Evidence.Replay.soundRefusal)
  -- Round 7's omitted-theorem probe: without the publication conjunct, `P_output_directory_exclusive`
  -- is taken by no driver-attested conjunct, so its open status there fails, and so does the trust
  -- report's list of premises open beyond the composed theorem.
  let noPublication ← without (· == ``Concrete.Native.publicationIO_contract)
  expectOne "the driver-attested contract without publication" catalog "P_output_directory_exclusive"
    .driverAttested noPublication
  unless openBeyondFailures env (noPublication .driverAttested) ==
      ["P_output_directory_exclusive is open beyond slice0_source_to_lcb, but the driver-attested contract does not take it"] do
    throwError "open-beyond control accepted the driver-attested contract without publication"
  -- A driver-attested contract without a registry theorem, or with a registry theorem under
  -- another statement, is refused.
  let driver := componentsOf .driverAttested
  unless registryFailures (driver.filter (·.theoremName != ``Concrete.Native.lcb_tracedImage)) ==
      [s!"{``Concrete.Native.lcb_tracedImage} is no driver-attested conjunct"] do
    throwError "registry control accepted the driver-attested contract without the traced LCB image"
  let restated := driver.map fun c => if c.theoremName == ``Concrete.Slice0EndToEnd.registered_lcb_image then
    { c with statement := mkConst ``Concrete.Premises.Slice0SourceToLCB } else c
  unless (registryFailures restated).length == 1 do
    throwError "registry control accepted the image step under the source-to-LCB statement"
  -- Round 7's weakened-theorem probe: a kernel-checked theorem of the image-validated contract
  -- without its last clause is refused as the proof of the conditional-stack conjunct (its type is
  -- not the conjunct), and the weakened contract is not the gate's restatement.
  let weakened := (componentsOf .conditionalStack).map fun c =>
    { c with theoremName := ``weakerSourceImageObservations }
  unless (← liftTermElabM <| componentFailures .conditionalStack weakened) ==
      [s!"conditional-stack image-validated: the type of {``weakerSourceImageObservations} is not {``Concrete.Certificate.ImageValidatedStatement}"] do
    throwError "contract control accepted the weakened image-validated theorem"
  let .thmInfo weaker ← getConstInfo ``weakerSourceImageObservations | throwError "expected the control theorem"
  let some full := restatedContract .conditionalStack | throwError "missing the image-validated restatement"
  if ← liftTermElabM <| matchesContract weaker.type full then
    throwError "contract control: the weakened image-validated contract matched the restatement"
  -- The propositions decide: `P_linker` with none is open everywhere (so its not-needed statuses
  -- fail), and data or unlocated declarations are refused as propositions.
  let linker := catalog.map fun (p, statuses) =>
    if p.id == "P_linker" then ({ p with propositions := [] }, statuses) else (p, statuses)
  unless (statusFailures roadmap env uses linker).length == 2 do
    throwError "status control: P_linker without propositions kept its not-needed statuses"
  for (id, bad) in [("P_isa", ``Concrete.ImageTheorem.TargetReference.machine),
      ("P_replay_identity", ``Nat.zero_le)] do
    let some p := all.find? (·.id == id) | throwError "missing {id}"
    let failures ← liftTermElabM <| propositionFailures { p with propositions := p.propositions ++ [bad] }
    unless failures.any (·.endsWith s!"{bad} is not a proposition") do
      throwError "proposition control accepted {bad} for {id}: {failures}"
  let some replay := all.find? (·.id == "P_replay_identity") | throwError "missing P_replay_identity"
  unless (← liftTermElabM <| propositionFailures { replay with propositions := [] }).length == 1 do
    throwError "proposition control accepted P_replay_identity without IdentityOf"
  -- The receipt and `concrete facts` print exactly that status. Controls: the receipt with `P_isa`
  -- worded retired, and with another trust class, each fail for exactly that line.
  for (name, text) in [("runtime receipt", runtimeReceipt), ("trusted base", "\n".intercalate trustedBaseLines)] do
    let failures := renderFailures text
    unless failures.isEmpty do throwError "{name}: {failures}"
  for (what, reword) in [("worded retired", fun (line : String) =>
        line.replace "] open on every receipt" "] retired by R-0746; open on every receipt"),
      ("in another trust class", fun (line : String) => line.replace "[environment]" "[env]")] do
    let reworded := "\n".intercalate ((runtimeReceipt.splitOn "\n").map fun line =>
      if line.startsWith "premise P_isa [" then reword line else line)
    unless (renderFailures reworded).map (·.startsWith "P_isa: the line") == [true] do
      throwError "status control accepted the receipt with P_isa {what}"
  for key in external do
    let entry := image key
    unless !entry.paths.isEmpty && entry.paths.eraseDups == entry.paths do
      throwError "invalid image path classification for {entry.premise.id}"
    match entry.use with
    | .dischargedByStackProof proposition name =>
      unless entry.premise.locations.any (fun
          | .declaration cited => cited == proposition
          | _ => false) do
        throwError "{entry.premise.id}: the catalog must cite its proposition {proposition}"
      unless ← dischargeMatches key proposition name do
        throwError "{entry.premise.id}: {name} does not establish {proposition} from replay"
    | .notNeededForCheckedImage | .residual => pure ()
  let stackProposition := ``Concrete.ImageTheorem.ImageStackAdequate
  unless (image .imageStack).use ==
      .dischargedByStackProof stackProposition ``ImageClaim.checkedStackAdequate do
    throwError "P_image_stack: expected its proposition and the proved-stack replay theorem"
  if ← dischargeMatches .imageStack stackProposition ``replayDecodes then
    throwError "discharge control accepted a theorem with a different conclusion"
  if ← dischargeMatches .imageStack ``readyStackAdequate ``ImageClaim.checkedStackAdequate then
    throwError "discharge control accepted the theorem against a different proposition"
  if ← dischargeMatches .imageStack ``chosenStackAdequate ``ImageClaim.checkedStackAdequate then
    throwError "discharge control accepted the theorem against a witness-chosen stack demand"
  if ← dischargeMatches .llvmPrinter stackProposition ``ImageClaim.checkedStackAdequate then
    throwError "discharge control accepted a stack theorem for the LLVM printer"
  for path in [LoweringPath.llvm, .lcbVerified, .lcbCompatibility] do
    let driverExpected := driverOnly path ++ [.linkInputs, .linker, .decoder, .loader, .runtime,
      .trapRendering, .imageStack] ++ commonValidated
    unless sameInventory (ImageBinding.openPremises path .driverAttested) driverExpected do
      throwError "wrong driver-attested receipt premises"
    for (claim, expected) in [(ImageClaim.conditionalStack, .imageStack :: commonValidated),
        (.provedStack, commonValidated)] do
      unless sameInventory (claim.openPremises path) expected do
        throwError "wrong image-validated receipt premises"
  let proved := ImageClaim.openPremises .llvm .provedStack
  unless !sameInventory (proved.filter (· != .isa)) commonValidated &&
      !sameInventory (.imageStack :: proved) commonValidated do
    throwError "receipt inventory controls accepted an omitted or extra premise"
  for p in all do
    IO.println s!"active {p.id}"
    if let some proposition := p.stageProposition then
      if let .str _ short := proposition then
        if short != p.id then IO.println s!"active {short}"
  for entry in discharges do
    IO.println s!"discharged {entry.id}"
  for entry in composed do
    IO.println s!"composed {entry.id}"
  for id in retiredIds do
    IO.println s!"retired {id}"
