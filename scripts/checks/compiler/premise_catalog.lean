import Lean.Elab.Command
import Concrete.Certificate
import Concrete.Evidence.Replay
import Concrete.Premises
import Concrete.Native.Build
import ConcreteChecks.NativeBoundary
import Concrete.NativeImage.Arm64Run
import Concrete.NativeImage.Arm64Fidelity
import Concrete.NativeImage.Arm64Process
import Concrete.Core.OwnerCorrespondence
import ConcreteSpec.Admission.Early
import ConcreteSpec.Spec.Slice1Ownership
import Concrete.IntegratedCore.DischargeTransfer
import Concrete.NativeImage.Receipt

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
        (∀ path, Beneath stage path → view after path = none) ∧
        ∃ prepared, ops.admitted stage prepared ∧ prepared.inventory = expected ∧
          ∃ held, view after destination = some (.directory held) ∧
            ∀ file ∈ prepared.files, (file.1.toString, Node.file file.2) ∈ held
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
    (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment)
    (original destination : System.FilePath)
    (occupied invalid : Refusal) (before resolved : World) :
    LeanRuntimePublication execute view changed time created p selection env original destination
        occupied invalid before resolved ↔
      ((execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved) →
        let ops := (publicationIO p selection env).interpret execute
        let acquisition := (acquire ops occupied destination).run.run resolved
        let stage := acquisition.1.toOption.map fun path => (path, (created acquisition.2).time)
        P_output_directory_exclusive changed destination stage (time before)
          (time ((transaction ops occupied invalid destination).run resolved).2) →
        view resolved destination = view before destination ∧
          ∃ active, active resolved none ∧ Contracts ops view active created destination) := by
  rfl

example {World : Type} {execute : {α : Type} → BaseIO α → StateM World α}
    {view : World → Filesystem} {changed : Nat → System.FilePath → Prop} {time : World → Nat} {created : World → Acquisition}
    {p : Policy} {selection : Selection} {env : Evidence.Replay.Environment}
    {original destination : System.FilePath}
    (occupied invalid : Refusal) (before resolved : World)
    (runtime : LeanRuntimePublication execute view changed time created p selection env
      original destination occupied invalid before resolved)
    (resolution : (execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved))
    (exclusive : (executionWindow ((publicationIO p selection env).interpret execute)
      changed time created occupied invalid destination before resolved).Exclusive destination) :
    let (result, after) :=
      (transaction ((publicationIO p selection env).interpret execute) occupied invalid destination).run resolved
    TransactionPost (StackAdmitted env p selection) destination (view before) result (view after) :=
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

private noncomputable def ops (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :=
  (publicationIO p selection env).interpret execute

private theorem resolution :
    (execute (publicationResult (resolveDestination destination).run)).run .before =
      (.ok destination, .resolved) := by
  simp [execute, StateT.run]

private theorem laws (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    Contracts (ops p selection env) view active created destination := by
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
  all_goals have absent := (‹Ready view active destination _ _› :).1
  all_goals simp [view] at absent

private theorem probeOccupied (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    ((ops p selection env).occupied destination none).run .resolved = (.ok true, .resolved) := by
  simp [ops, Ops.interpret, StateT.run, execute]

private theorem runBind {α β : Type} (action : ExceptT Refusal (StateM World) α)
    (next : α → ExceptT Refusal (StateM World) β) (world : World) :
    ((action >>= next).run).run world =
      (let (result, after) := action.run.run world
       (ExceptT.bindCont next result).run after) := rfl

private theorem exclusive (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    (executionWindow (ops p selection env) (fun _ _ => False) (fun _ => 0)
      created occupied occupied destination .before .resolved).Exclusive destination := by
  refine ⟨Nat.le_refl _, ?_, fun _ _ _ _ changed => changed.elim⟩
  have refused : ((acquire (ops p selection env) occupied destination).run).run .resolved =
      (.error occupied, .resolved) := by
    rw [acquire, runBind, requireAbsent, runBind]
    have probe : (ExceptT.mk ((ops p selection env).occupied destination none)).run.run
        World.resolved = (.ok true, .resolved) := probeOccupied p selection env
    rw [probe]
    rfl
  intro owned mem
  simp [executionWindow, refused, Except.toOption] at mem

example (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    let (result, after) := (transaction (ops p selection env) occupied occupied destination).run .resolved
    TransactionPost (StackAdmitted env p selection) destination (view .before) result (view after) := by
  have runtime : LeanRuntimePublication execute view (fun _ _ => False) (fun _ => 0)
      created p selection env destination destination occupied occupied .before .resolved := by
    exact fun _ _ => ⟨rfl, active, ⟨rfl, rfl⟩, laws p selection env⟩
  exact publicationIO_contract (execute := @execute) (p := p) (selection := selection) (env := env)
    occupied occupied World.before World.resolved runtime resolution (exclusive p selection env)

-- The same antecedents refute the premise with its consequent replaced by False.
example (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    ¬ ((execute (publicationResult (resolveDestination destination).run)).run .before =
        (.ok destination, .resolved) →
      (executionWindow (ops p selection env) (fun _ _ => False) (fun _ => 0)
        created occupied occupied destination .before .resolved).Exclusive destination → False) :=
  fun mutant => mutant resolution (exclusive p selection env)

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

/-- The file the model's producer leaves in the stage. -/
private def image : FilePath × ByteArray := ("lcb.exe", ⟨#[127, 69, 76, 70]⟩)

/-- `files` added to the directory `stage`. -/
private def leave (stage : FilePath) (files : List (FilePath × ByteArray)) (before : World) : World :=
  let children := files.map fun (path, bytes) => (path.toString, Node.file bytes)
  let present := match before.fs stage with
    | some (.directory present) => present
    | _ => []
  {before with fs := fun path =>
    if path = stage then some (.directory (present ++ children)) else before.fs path}

-- Both executions use the production candidate generator and retry the same exclusive mkdir.
-- In both the producer leaves `image` in the stage; its outcome selects either cleanup or publication.
private def ops (accept : Bool) : Ops (StateM World) IO.Error where
  admitted _ prepared := prepared.files = [image]
  occupied path _ := fun before => (.ok (before.fs path).isSome, {before with time := before.time + 1})
  allocate _ := createFirstSibling mkdir candidates
  prepare stage := fun before =>
    (if accept then .ok ⟨⟨image.1.toString :: (artifactNames []).toList, buildRecords [], [image]⟩, rfl⟩
      else .error error, leave stage [image] before)
  write stage records := fun before => (.ok (), leave stage records before)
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
    have different : destination ≠ stage := fun h => apart.1 (h ▸ List.prefix_rfl)
    refine ⟨⟨(ite_eq_right different).trans ready.1, ⟨_, ite_eq_left rfl⟩, ready.2.2⟩, fun prepared _ => ?_⟩
    have left : prepared.val.files = [image] := prepared.property
    rw [left]
    exact ⟨_, ite_eq_left rfl, fun file mem => List.mem_append_right _ (List.mem_map_of_mem mem)⟩
  · intro stage records before apart ready
    have different : destination ≠ stage := fun h => apart.1 (h ▸ List.prefix_rfl)
    refine ⟨⟨(ite_eq_right different).trans ready.1, ⟨_, ite_eq_left rfl⟩, ready.2.2⟩, ?_⟩
    rintro files ⟨children, listing, held⟩
    refine ⟨_, ite_eq_left rfl, fun file mem => List.mem_append_left _ ?_⟩
    rw [listing]
    exact held file mem
  · intro stage before ready
    exact ⟨ready, fun _ held => held⟩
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

/-- The validation with the two sorts replaced by the permutation test, which the kernel reduces. -/
private theorem validate_perm (expected : Inventory) (actual : List Entry) :
    validate expected actual = (expected.all SafeName && decide expected.Nodup && actual.all (·.regular) &&
      expected.isPerm (actual.map (·.name))) := by
  unfold validate
  congr 1
  rw [Bool.eq_iff_iff, beq_iff_eq, List.isPerm_iff]
  constructor
  · intro same
    exact (List.mergeSort_perm _ _).symm.trans (same ▸ List.mergeSort_perm (actual.map Entry.name) _)
  · intro perm
    have trans (a b c : String) : decide (a ≤ b) = true → decide (b ≤ c) = true → decide (a ≤ c) = true := by
      simpa using String.le_trans
    have total (a b : String) : (decide (a ≤ b) || decide (b ≤ a)) = true := by simpa using String.le_total a b
    refine List.Perm.eq_of_pairwise (le := fun a b => decide (a ≤ b) = true) ?_
      (List.pairwise_mergeSort trans total _) (List.pairwise_mergeSort trans total _)
      (((List.mergeSort_perm _ _).trans perm).trans (List.mergeSort_perm _ _).symm)
    intro a b _ _ ab ba
    exact String.le_antisymm (by simpa using ab) (by simpa using ba)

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
  · simp only [window, executionWindow, transaction, commit, validate_perm]
    cases accept <;> decide +kernel
  · intro owned mem
    rw [retryAcquisition] at mem
    obtain rfl : owned = (next, 6) := by simpa using mem.symm
    simp only [window, executionWindow, transaction, commit, validate_perm]
    cases accept <;> decide +kernel

private def retryResult := (transaction (ops false) error error destination).run withStale

example : TransactionPost (ops false).admitted destination withStale.fs retryResult.1 retryResult.2.fs :=
  transaction_contract (laws false) error error withStale rfl

example :
    (match retryResult.1 with
      | .refused _ (.removed stage) => some stage
      | _ => none) = some next ∧
    (retryResult.2.fs first).isSome = true ∧ (retryResult.2.fs next).isNone = true := by
  decide +kernel

private def published := (transaction (ops true) error error destination).run withStale

example : TransactionPost (ops true).admitted destination withStale.fs published.1 published.2.fs :=
  transaction_contract (laws true) error error withStale rfl

example :
    (match published.1 with
      | .published inventory => inventory
      | .refused .. => []) = ["lcb.exe", "runtime-premises.txt"] ∧
    (match published.2.fs destination with
      | some (.directory children) => (entries children).map (·.name)
      | _ => []) = ["lcb.exe", "runtime-premises.txt"] ∧
    (match published.2.fs destination with
      | some (.directory (("lcb.exe", .file bytes) :: _)) => bytes.data.toList
      | _ => []) = image.2.data.toList ∧
    (published.2.fs first).isSome = true ∧ (published.2.fs next).isNone = true ∧
    published.2.time = 9 := by
  simp only [published, transaction, commit, validate_perm]
  decide +kernel

end PublicationRetryControl

example (destination : System.FilePath) (label : String) :
    freshSibling destination label = (do
      let parent ← IO.FS.realPath (destination.parent.getD ".")
      let pid ← IO.Process.getPID
      IO.ofExcept (← createFirstSibling (fun path => (IO.FS.createDir path).toBaseIO)
        (siblingCandidates parent (destination.fileName.getD "") label pid))) := rfl

example (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    publicationIO p selection env = {
  admitted := StackAdmitted env p selection
  occupied path _ := publicationResult <| (toolIO "inspect the output directory" (occupiedPath path)).run
  allocate dir := publicationResult <| (toolIO "create the build stage" do
    IO.FS.createDirAll (dir.parent.getD ".")
    freshSibling dir "build").run
  prepare stage := publicationResult <| (do
    liftExcept (prepareBuilds p selection env stage (← buildSelection p stage selection))
    : ExceptT Refusal IO {prepared // StackAdmitted env p selection stage prepared}).run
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

example (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) (stage : System.FilePath)
    (built : PlannedBuilds selection p stage) :
    prepareBuilds p selection env stage built = (do
      let ⟨_, within⟩ ← admitStack selection built.val
      let receipts ← receiptRecords env selection built.val
      let publication := prepared env p stage selection built.val
      return ⟨{ publication with records := publication.records ++ receipts }, built, rfl, rfl, within⟩) := rfl

example (stage : System.FilePath) (cleanup : Refusal) :
    reportCleanup stage cleanup =
      (liftM <| discard (writeOutput "stderr" IO.getStderr
        s!"cleanup of {stage} also failed: {cleanup.render}\n").run) := rfl

example (selection : Selection) :
    publicationReceipt selection =
      writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n" := rfl

example (p : Policy) (original : System.FilePath) (selection : Selection)
    (env : Evidence.Replay.Environment) :
    buildInto p original selection env = buildIntoWith (publicationIO p selection env) original := rfl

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

-- The O-IW discharge: per-program O-IW (`Arm64Claim.ImageReturnWords`) at the image of every traced
-- build of a selection, on either route, for which the image-validated receipt's producer gives a
-- file, for the output of the selection's registered run, under the registered aarch64-linux policy
-- at the receipt's profile. `accepts` is what the theorem may assume of the build; the contract
-- takes the producer's success.
private def routeReturnWordsWith
    (accepts : Concrete.Evidence.Replay.Environment → NativePolicy.Policy → System.FilePath →
      Concrete.Driver.Selection → Concrete.Native.Trace → List UInt8 → List UInt8 → Prop) : Prop :=
  ∀ {env : Concrete.Evidence.Replay.Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Concrete.Driver.Selection} {trace : Concrete.Native.Trace} {text file : List UInt8},
    accepts env policy cwd s trace text file →
    ∃ c plan, Concrete.NativeImage.Receipt.traced policy cwd s trace = .ok (c, plan) ∧
      ∃ aarch64 : (Concrete.Native.Receipt.profile s plan).target = .aarch64Linux,
        ∀ views : Concrete.NativeImage.Arm64Claim.Models (Concrete.Native.Receipt.profile s plan) aarch64,
          Concrete.NativeImage.Arm64Claim.ImageReturnWords views
            (c.output : Concrete.Interfaces.LCBInput
              (Concrete.Driver.productionProfile .lcb s.target s.ssaWork s.imageStack)) trace.lcbBuild.image

private def routeReturnWordsContract : Prop :=
  routeReturnWordsWith fun env policy cwd s trace text file =>
    Concrete.NativeImage.Receipt.issue env policy cwd s trace text = .ok file

-- A different proposition: O-IW from the replay check's acceptance alone, which does not run the
-- O-IW checks.
private def replayReturnWords : Prop :=
  routeReturnWordsWith fun _ policy cwd s trace _ _ =>
    ∃ c plan, Concrete.NativeImage.Receipt.traced policy cwd s trace = .ok (c, plan) ∧
      Concrete.NativeImage.ImageReplay.replayCheck (Concrete.Native.Receipt.profile s plan)
        s.input trace.lcbBuild.image = true

-- Another: the checked route only.
private def checkedReturnWords : Prop :=
  routeReturnWordsWith fun env policy cwd s trace text file =>
    s.route = .checked ∧ Concrete.NativeImage.Receipt.issue env policy cwd s trace text = .ok file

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

-- The composed LLVM theorem, written independently over the same bundle: the printer premise on every
-- well-formed BIR the bundle's emitter accepts, and the conclusion at the exact module bytes.
private def checkerPrints {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile) : Prop :=
  match profile, passes with
  | ⟨.llvm, _, _, _, _⟩, passes =>
    ∀ bir output, Concrete.Interfaces.BIR.WF (language := sliceLanguage slice0) bir →
      (registry passes).emit.run bir = .ok output →
      Concrete.Interfaces.P_print (language := sliceLanguage slice0) bir output
  | ⟨.lcb, _, _, _, _⟩, _ => True

private def sourceToLLVMWith (bundle : (profile : Concrete.Interfaces.Profile) → Passes slice0 profile)
    (premise : ∀ {profile : Concrete.Interfaces.Profile}, Passes slice0 profile → Prop)
    (post : ∀ {profile : Concrete.Interfaces.Profile}, ConcreteSpec.Core.SourcePathSpan.Project →
      ConcreteSpec.Surface0.Program → LLVMInput profile → Prop) : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LLVMInput ⟨.llvm, target, maxSlots, maxStack, maxWork⟩},
    premise (bundle ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) →
    (Registry.pipeline (bundle ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) route).run input =
      .ok output →
    ∃ stream ast tree program,
      (registry (bundle ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)).lexer.run input = .ok stream ∧
      Lexes input stream ∧
      (registry (bundle ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      post input.project program output

private def llvmRefines {profile : Concrete.Interfaces.Profile}
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (output : LLVMInput profile) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  ProgramSafe src (project, program) ∧
    ∀ behavior, Concrete.Interfaces.llvmBehaviors output.packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p, src.finite (project, program) p ∧ src.safe (project, program) p ∧
          (∀ e ∈ trace, src.permitted (project, program) e) ∧ src.result (project, program) p o ∧
          src.trace (project, program) p = trace
      | .diverges trace => ∃ run, src.diverges (project, program) run ∧
          ConcreteSpec.Transition.SameInfiniteTrace (fun i => src.trace (project, program) (run i)) trace
      | .wrong => False

private def sourceToLLVMContract : Prop := sourceToLLVMWith checkerPasses checkerPrints llvmRefines

-- Controls: a safety-only conclusion (proved by the registered theorem), and the registered
-- conclusion with the printer premise left out of the statement.
private theorem safetyOnlyToLLVM :
    sourceToLLVMWith checkerPasses checkerPrints (fun project program _ =>
      ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program)) := by
  intro target maxSlots maxStack maxWork route input output print ran
  obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, safe, _⟩ :=
    Concrete.Slice0EndToEnd.registered_refines_llvm route print ran
  exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, safe⟩

private def printerlessToLLVM : Prop := sourceToLLVMWith checkerPasses (fun _ => True) llvmRefines

-- The LLVM image step, written independently: from the source, through a handoff that consumes the
-- exact module pair, under the printer premise and the LLVM-path premises at that pair.
private abbrev llvmImageProfile (profile : Concrete.ImageTheorem.Profile) : Concrete.Interfaces.Profile :=
  ⟨.llvm, profile.target, profile.maxBIRSlots, profile.maxImageStackBytes, profile.maxSSAWork⟩

private def checkerModules {profile : Concrete.Interfaces.Profile} (output : LLVMInput profile) :
    ByteArray × ByteArray :=
  (output.bytesAt .component, output.bytesAt .launcher)

private def checkerLLVMHandoff (profile : Concrete.ImageTheorem.Profile) (tools : NativeTools)
    (resolve : ToolResolver) (output : LLVMInput (llvmImageProfile profile))
    (build : RegistryLLVMBuild) : Prop :=
  (∃ pin binary, profile.invocation .llvmComponentObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary (output.bytesAt .component) build.componentObject) ∧
  (∃ pin binary, profile.invocation .llvmLauncherObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary (output.bytesAt .launcher) build.launcherObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.componentObject, build.launcherObject] build.linkInputs build.image)

private def checkerLLVMBehaviors {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (llvmImageProfile profile)) : Prop :=
  let interpreted : Behavior (sliceLanguage slice0).operands.Event → Prop :=
    Concrete.Interfaces.llvmBehaviors output.packageBytes
  let modules := checkerModules output
  (∀ q, n.llvmModule.finite modules q →
    n.llvmModule.safe modules q ∧
    (∀ e ∈ n.llvmModule.trace modules q, n.llvmModule.permitted modules e) ∧
    ∃ behavior, interpreted behavior ∧
      match behavior with
      | .terminates _ trace => ConcreteSpec.Transition.TracePrefix (n.llvmModule.trace modules q) trace
      | .diverges trace => ∃ i, ConcreteSpec.Transition.TracePrefix (n.llvmModule.trace modules q) (trace i)
      | .wrong => True) ∧
  (∀ q o, n.llvmModule.finite modules q → n.llvmModule.result modules q o →
    interpreted (.terminates o (n.llvmModule.trace modules q))) ∧
  (∀ run, n.llvmModule.diverges modules run → ∃ trace, interpreted (.diverges trace) ∧
    ConcreteSpec.Transition.SameInfiniteTrace (fun i => n.llvmModule.trace modules (run i)) trace) ∧
  (∀ q, n.llvmModule.stuck modules q → interpreted .wrong)

private def checkerLLVMPremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (llvmImageProfile profile)) (build : RegistryLLVMBuild) : Prop :=
  n.llvmWellFormed (checkerModules output) ∧
  checkerLLVMBehaviors n output ∧
  (n.llvmWellFormed (checkerModules output) →
    Concrete.Contracts.Refines n.llvmModule n.objectOperands (checkerModules output)
      [build.componentObject, build.launcherObject]) ∧
  Concrete.Contracts.Refines n.objectOperands n.objects [build.componentObject, build.launcherObject]
    build.linkInputs ∧
  ImagePremises n build.linkInputs build.image

private def llvmImageConclusion {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (passes : Passes slice0 (llvmImageProfile profile)) (input : Source) (image : ByteArray) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧ Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    ProgramSafe src (input.project, program) ∧
    (∀ env, LaunchReady n image env → ∀ q, n.process.finite (image, env) q →
      n.process.safe (image, env) q) ∧
    (∀ env, RunReady n image env → ∀ q o, n.process.finite (image, env) q →
      n.process.result (image, env) q o →
        ∃ p, src.finite (input.project, program) p ∧ src.result (input.project, program) p o) ∧
    (∀ env, RunReady n image env → ∀ run, n.process.diverges (image, env) run →
      ∃ source, src.diverges (input.project, program) source) ∧
    ((∃ o, src.observes (input.project, program) o) →
      ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o)

-- The registered output of an LLVM run of the independently assembled bundle.
private def llvmRunOutput {route : Route} {profile : Concrete.ImageTheorem.Profile}
    (run : Concrete.Premises.NativeRun .llvm checkerPasses route profile) :
    LLVMInput (llvmImageProfile profile) :=
  run.output

private def llvmImageStepWith
    (handoff : (profile : Concrete.ImageTheorem.Profile) → NativeTools → ToolResolver →
      LLVMInput (llvmImageProfile profile) → RegistryLLVMBuild → Prop) : Prop :=
  ∀ (route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : Concrete.Premises.NativeRun .llvm checkerPasses route profile),
    checkerPrints (checkerPasses (llvmImageProfile profile)) →
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
      (build : RegistryLLVMBuild),
      handoff profile tools resolve (llvmRunOutput run) build →
      checkerLLVMPremises n (llvmRunOutput run) build →
      llvmImageConclusion n (checkerPasses (llvmImageProfile profile)) run.input build.image

private def llvmImageStepContract : Prop := llvmImageStepWith checkerLLVMHandoff

-- Controls: no handoff, and a handoff that consumes some module pair, not the run's.
private def unboundLLVMImageStep : Prop := llvmImageStepWith fun _ _ _ _ _ => True

private def foreignLLVMImageStep : Prop :=
  llvmImageStepWith fun profile tools resolve _ build =>
    ∃ other, checkerLLVMHandoff profile tools resolve other build

/-- What this gate expects of one composed theorem of the catalog: its source contract, its image
step, the catalog premises its source contract takes, the lowering paths whose other premises stay
open beyond it, and statements that must not equal either
contract. -/
private structure ComposedContract where
  id : String
  source : Name
  image : Name
  hypotheses : List Key
  paths : List LoweringPath
  sourceControls : List Name
  imageControls : List Name

private def composedContracts : List ComposedContract := [
  ⟨"slice0_source_to_lcb", ``sourceToLCBContract, ``imageStepContract, [], [.lcbVerified, .lcbCompatibility],
    [``safetyOnlyToLCB, ``boundedToLCB], [``unboundImageStep, ``foreignHandoffImageStep]⟩,
  ⟨"slice0_source_to_llvm", ``sourceToLLVMContract, ``llvmImageStepContract, [.image .llvmPrinter], [.llvm],
    [``safetyOnlyToLLVM, ``printerlessToLLVM], [``unboundLLVMImageStep, ``foreignLLVMImageStep]⟩]

/-- The premises open beyond a composed theorem: every external premise of one of its paths that it
does not take as a hypothesis, then the Lean and publication premises. -/
private def openPremises (contract : ComposedContract) : List Key :=
  ((external.filter fun key => (image key).paths.any contract.paths.contains).map Key.image).filter
      (!contract.hypotheses.contains ·) ++
    [.leanKernel, .leanCompiler, .leanRuntime, .outputDirectoryExclusive]

/-- The end of the line this gate expects of the composed theorem `id`: its hypotheses, when it takes
a catalog premise, then the premises open beyond it. Empty for an unexpected one. -/
private def expectedPremises (id : String) : String :=
  match composedContracts.find? (·.id == id) with
  | none => ""
  | some contract =>
    (if contract.hypotheses.isEmpty then "" else
      s!"hypothesis: {", ".intercalate (contract.hypotheses.map Key.id)}; ") ++
    s!"open beyond its conclusion: {", ".intercalate ((openPremises contract).map Key.id)}"

/-- The proposition a control states: its type when it is a theorem, itself when it is a statement. -/
private def controlStatement (control : Name) : CommandElabM Expr := do
  match ← getConstInfo control with
  | .thmInfo info => return info.type
  | info => return mkConst info.name

private def matchesContract (type contract : Expr) : MetaM Bool :=
  Meta.withDefault <| Meta.isDefEq type contract

private def commonValidated : List ExternalPremise :=
  [.loader, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa, .processFidelity,
    .buildOrchestration, .digestBinding]

private def driverOnly : LoweringPath → List ExternalPremise
  | .llvm => [.llvmPrinter, .llvmModuleWellFormed, .llvmModuleSemantics, .llvmObject]
  | .lcbVerified => [.lcbNative, .runtimeLowering, .assembler]
  | .lcbCompatibility => [.lcbCompatibility, .runtimeLowering, .assembler]

/-- The image-receipt status this gate expects of the premise `key` names, computed from the
receipt inventories it checks below (`ImageClaim.openPremises`, for each receipt kind: the
conditional-stack and the proved-stack claim, on every lowering path that has the premise) and the
theorem the catalog registers for it:

* open on every image-validated receipt: `open on image-validated receipts`;
* open on conditional-stack receipts and absent from proved-stack ones: `discharged for proved-stack
  receipts by T`, where `T` is the registered theorem, checked by `dischargeMatches` to establish
  the premise's proposition from the proved-stack replay;
* absent from every image-validated receipt: no status.

Any other inventory, or a discharge without a checked theorem, has no status this gate allows. -/
private def expectedImageStatus (key : ExternalPremise) : CommandElabM (Option String) := do
  let id := (image key).premise.id
  let kinds := (([LoweringPath.llvm, .lcbVerified, .lcbCompatibility].filter
      (·.premises.contains key)).map fun path =>
    ((ImageClaim.openPremises path .conditionalStack).contains key,
      (ImageClaim.openPremises path .provedStack).contains key)).eraseDups
  match kinds with
  | [(true, true)] => return some "open on image-validated receipts"
  | [(false, false)] => return none
  | [(true, false)] =>
    let .dischargedByStackProof proposition name := (image key).use
      | throwError "{id}: absent from proved-stack receipts without a registered discharge theorem"
    unless ← dischargeMatches key proposition name do
      throwError "{id}: {name} does not establish {proposition} from replay"
    return some s!"discharged for proved-stack receipts by {name}"
  | _ => throwError "{id}: its image-validated receipt inventories give it no status this gate allows"

/-- The line this gate expects for the catalog premise `p` in the build receipt and `concrete facts`,
with the image-receipt status `status`: its id, trust class, `assumed`, its catalog statement and
locations verbatim. The text is this gate's, not the renderer's (`Premise.line`). -/
private def expectedLine (p : Premise) (status : Option String) : String :=
  s!"premise {p.id} [{p.trust.name}] assumed :: {p.statement.render} ({p.location})" ++
    (status.map fun use => s!" [image receipt: {use}]").getD ""

/-- The row this gate expects for `p` in the stage-interface trusted-base table (`Premise.tableRow`). -/
private def expectedRow (p : Premise) (status : Option String) : String :=
  s!"| `{p.id}` | {p.trust.name} | {p.location} | {p.statement.render} | assumed | {status.getD "—"} |"

/-- The status check on a rendering of the catalog: each line of `rendered` equals the line of
`expected` at the same position, and the two have the same lines. One message per differing line,
naming the rendering, the line and both texts. -/
private def lineFailures (name rendered : String) (expected : List String) : List String :=
  let lines := rendered.splitOn "\n"
  (List.range (max lines.length expected.length)).filterMap fun n =>
    if lines[n]? == expected[n]? then none else
      some s!"{name} line {n + 1}: rendered {repr (lines[n]?.getD "<none>")}, expected {repr (expected[n]?.getD "<none>")}"

/-- What `concrete facts` says of who checks a build, and on which premises (`buildCheckFacts`). The text
is this gate's: a compiler-checked build worded as kernel-checked fails it. -/
private def expectedBuildChecks : List String :=
  ["build check: compiler-checked: every published build; compiled code makes its checks (concrete build; again concrete verify --compiled, verify-image --compiled and the installed verify-image) and no kernel does, on P_lean_compiler, P_lean_runtime",
    "build check: kernel-checked: only what the release audit accepts (concrete verify; for an LCB image, the development CLI's verify-image); the Lean kernel evaluates Concrete.Native.Verify.lcb, llvm and lcbImage, on P_lean_kernel, P_replay_identity; file reads, native digests and the reproduction stay in compiled code, on P_lean_compiler, P_lean_runtime",
    "build check: no published file says that a kernel checked it; only the audit's output does, for the files it read"]

/-- The stack-bound lines `concrete facts` prints, one per target and backend: conditional on these
premises on the one target with a final-image checker, `notEstablished` on the others. -/
private def expectedStackFacts : List String :=
  [("x86_64-linux", false), ("aarch64-linux", true), ("aarch64-macos", false)].flatMap fun (target, checked) =>
    ["LLVM", "LCB"].map fun backend =>
      s!"stack bound {backend} {target}: " ++
        if checked then
          "conditional on P_launch, P_stack_provision, P_isa, P_isa_aarch64, P_process_fidelity, P_build_orchestration, P_output_directory_exclusive, P_lean_compiler, P_lean_runtime for every image the final-image checker accepts, else notEstablished; compared with [policy] max-stack-bytes after linking"
        else
          s!"notEstablished (no final-image checker for {target}); a manifest that sets [policy] max-stack-bytes is refused"

/-- The catalog prose the build receipt, `concrete facts` and the trusted-base table print, by
where it is: each premise's statement, each image premise's name, each composed theorem's scope and
image text, the build-route, image-obligation and stack-budget lines, and the chains' proved links
and gaps (`Concrete.Chain.provedLinks`, `Concrete.Chain.continuation`). Every other text of those
renderings is this gate's own (`expectedLine`, `expectedRow`, the composed and discharge lines) or
a Lean name; the chain lines are this gate's too (`expectedChainLine`), around the proved links' and
gaps' prose. -/
private def catalogProse (premises : List Premise) (composedEntries : List ComposedTheorem) :
    List (String × Prose) :=
  premises.map (fun p => (s!"{p.id} statement", p.statement)) ++
    external.map (fun key => (s!"{(image key).premise.id} name", ((image key).name : Prose))) ++
    composedEntries.flatMap (fun entry => [(s!"{entry.id} scope", entry.scope), (s!"{entry.id} image step", entry.image)]) ++
    [("build route", buildRoute), ("image obligation", imageObligation), ("stack budget", stackBudgetStatus)] ++
    [Concrete.Interfaces.BackendKind.lcb, .llvm].flatMap fun backend =>
      (Concrete.Chain.provedLinks backend).map (fun link => ("proved link", link.composes)) ++
        (Concrete.Chain.continuation backend).map (fun gap => ("gap", (gap.issue : Prose)))

/-- The source-boundary failures of the catalog prose (`catalogProse`): each refusal of a piece of
prose (`Concrete.Premises.Prose.refusals` with `env.contains`: a status word, a literal premise id
or a catalog id anywhere in what it renders as, or a declaration it names that `env` lacks); and, for
each premise, each reason its statement or its locations may not fill a cell of the stage-interface
table (`Concrete.Premises.cellRefusals`), whose renderer `Premise.tableRow` prints them there. -/
private def sourceFailures (env : Environment) (premises : List Premise)
    (composedEntries : List ComposedTheorem) : List String :=
  (catalogProse premises composedEntries).flatMap (fun (place, prose) =>
    (prose.refusals env.contains).map fun reason => s!"free prose ({place}): {reason}") ++
  premises.flatMap fun p =>
    (cellRefusals p.statement.render).map (fun reason => s!"table cell ({p.id} statement): {reason}") ++
      (cellRefusals p.location).map fun reason => s!"table cell ({p.id} locations): {reason}"

/-- The pages whose every line is hand-written prose but the generated trusted-base table's rows:
the stage-interface page, which holds that table, the Slice 0 README, the compiler's README and the
ISA conformance page, which describe the trusted base (`handWrittenFailures`). -/
private def scannedPages : List String :=
  ["docs/compiler/STAGE_INTERFACES.md", "docs/slice0/README.md", "Concrete/README.md",
    "docs/slice0/isa-conformance.md"]

/-- `line` as the status-word scan reads it on a hand-written page: each qualified name in it (a
maximal run of letters, digits, `_`, `'` and `.` holding a `.` between two of the others, its
trailing `.`s dropped) that is the full name of a declaration `declared` holds is replaced by a
space. Such a name is the source's, fixed by its declaration
(`Concrete.Interfaces.OwnersResolved`, `ConcreteSpec.Admission.DischargeTransfer`), not prose; a
short name, a file name or an English word is scanned. The premise-id scan reads the whole line,
names included. `declared` is this gate's environment: a name resolves if its declaration is in it,
directly or transitively imported (the `Concrete.Core.OwnerCorrespondence`,
`ConcreteSpec.Admission.Early`, `ConcreteSpec.Spec.Slice1Ownership` and
`Concrete.IntegratedCore.DischargeTransfer` imports name the modules the pages cite, though the
names also resolve transitively without them). A name whose declaration leaves the environment is
scanned, and refused if it holds a status word. -/
private def withoutDeclarationNames (declared : Name → Bool) (line : String) : String :=
  let identifier (c : Char) := c.isAlphanum || c == '_' || c == '\'' || c == '.'
  -- `token` and `out` are reversed, so each character is added once.
  let flush (token out : List Char) : List Char :=
    let name := String.ofList (token.dropWhile (· == '.')).reverse
    if (name.splitOn ".").length > 1 && declared name.toName then
      token.takeWhile (· == '.') ++ ' ' :: out
    else token ++ out
  let rec go (token out : List Char) : List Char → List Char
    | [] => flush token out
    | c :: rest => if identifier c then go (c :: token) out rest else go [] (c :: flush token out) rest
  String.ofList (go [] [] line.toList).reverse

/-- The failures of the hand-written page `path` whose text is `text`: on each line that is not one
of `generated` (the trusted-base table rows this gate computes, `expectedRow`, which
`scripts/checks/compiler/slice0_trusted_base.sh` compares with the table's rows), each status word
(`Concrete.Premises.statusRefusals`, of the line without the declaration names `declared` holds,
`withoutDeclarationNames`) and each premise id (`Concrete.Premises.idRefusals`, of the whole line),
both read through `Concrete.Premises.scanTexts`; and each such refusal of the page's lines read as
one text (a generated row read as an empty line) that no single line has, a phrase broken across
lines. Every other line is scanned: a heading, a code fence, an HTML comment or a copied table
header ends or hides nothing. A premise's id and status are printed only in the generated table and
on the lines the gates compute. -/
private def pageFailures (declared : Name → Bool) (generated : List String) (path text : String) :
    List String :=
  let lines := (text.splitOn "\n").map fun line => if generated.contains line then "" else line
  let named := lines.map (withoutDeclarationNames declared)
  let perLine := (lines.zip named).zipIdx.flatMap fun ((line, unnamed), n) =>
    (statusRefusals unnamed ++ idRefusals line).map fun reason => (n + 1, reason)
  let whole := (statusRefusals ("\n".intercalate named) ++ idRefusals ("\n".intercalate lines)).filter
    fun reason => !perLine.any (·.2 == reason)
  perLine.map (fun (n, reason) => s!"{path}:{n}, hand-written prose: {reason}") ++
    whole.map fun reason => s!"{path}, hand-written prose across lines: {reason}"

/-- The failures of the hand-written pages (`scannedPages`) `read` returns: a missing page, and each
failure of a page read (`pageFailures`). -/
private def handWrittenFailures (declared : Name → Bool) (generated : List String)
    (read : String → Option String) : List String :=
  scannedPages.flatMap fun path =>
    match read path with
    | none => [s!"{path} was not read"]
    | some text => pageFailures declared generated path text

/-- The line this gate expects for the registered chain `entry` in `concrete facts`
(`Concrete.Driver.ChainEntry.line`): its slots and their theorems, its witness and the premises
`scripts/checks/compiler/theorem_chain.lean` checks are exactly the ones its route's stages name
(`ChainEntry.premises`), its root and driver theorems, and the composer's gaps and proved links,
whose prose this gate's source check covers. The text is this gate's, not the renderer's. -/
private def expectedChainLine (entry : Driver.ChainEntry) : String :=
  let backend : Concrete.Interfaces.BackendKind → String := fun | .lcb => "lcb" | .llvm => "llvm"
  let route : Route → String := fun | .checked => "checked" | .unchecked => "unchecked"
  let slots := (Concrete.Chain.routeSlots entry.key.route).slots.map fun s =>
    let b := entry.binding s
    if b.witness == b.coverage then s!"{s.slot.field} {b.witness}"
    else s!"{s.slot.field} {b.witness} ({b.coverage})"
  let premises := if entry.premises.isEmpty then "" else
    s!" under {", ".intercalate (entry.premises.map Key.id)}"
  let gaps := (Concrete.Chain.continuation entry.key.backend).map fun g =>
    s!"gap {g.issue} {g.statement} ({g.source.name} -> {g.target.name})"
  let links := (Concrete.Chain.provedLinks entry.key.backend).map fun l =>
    s!"proved {l.source.name} -> {l.target.name} under the hypotheses of {", ".intercalate (l.proofs.map toString)}" ++
      if l.composes.isEmpty then "" else s!" from {l.composes.render}"
  s!"chain slice {entry.key.slice.val} {backend entry.key.backend} {route entry.key.route}: " ++
    " -> ".intercalate slots ++
    s!"; witness {entry.spine}{premises} derives {entry.root} : {entry.rootStatement} by " ++
    s!"Concrete.Chain.compose; {entry.driver.1} transfers it to the driver's run; then " ++
    "; ".intercalate (gaps ++ links)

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
  let .inductInfo keyInfo ← getConstInfo ``Key | throwError "expected an inductive"
  unless keys.eraseDups == keys && keys.length == external.length + keyInfo.ctors.length - 1 do
    throwError "the catalog keys must name each external premise and each other Key constructor exactly once"
  unless composed.map (·.id) == composedContracts.map (·.id) do
    throwError "composed theorem inventory: expected exactly {composedContracts.map (·.id)}"
  for (entry, contract) in composed.zip composedContracts do
    let some (.defnInfo proposition) := env.find? entry.proposition
      | throwError "{entry.id}: {entry.proposition} is not a definition"
    unless (← liftTermElabM <| matchesContract proposition.value (mkConst contract.source)) do
      throwError "{entry.id}: expected the independent contract {contract.source}"
    unless (← liftTermElabM <| stageDischargeMatches entry.proposition entry.theoremName) do
      throwError "{entry.id}: {entry.theoremName} does not establish {entry.proposition}"
    unless entry.hypotheses == contract.hypotheses do
      throwError "{entry.id}: its hypotheses must be exactly the catalog premises its source contract takes"
    unless entry.openBeyond == openPremises contract do
      throwError "{entry.id}: open premises must be exactly its lowering paths' others, the Lean and the publication premises"
    for key in entry.hypotheses ++ entry.openBeyond do
      unless keys.contains key do
        throwError "{entry.id}: {key.id} is not an active premise"
    let some (.defnInfo step) := env.find? entry.imageStatement
      | throwError "{entry.id}: {entry.imageStatement} is not a definition"
    if entry.image.isEmpty then
      throwError "{entry.id}: missing description of the image step"
    unless (← liftTermElabM <| matchesContract step.value (mkConst contract.image)) do
      throwError "{entry.id}: {entry.imageStatement} must be the registry image step with the exact output-to-image handoff"
    unless (← liftTermElabM <| stageDischargeMatches entry.imageStatement entry.imageTheorem) do
      throwError "{entry.id}: {entry.imageTheorem} does not establish {entry.imageStatement}"
    if (← liftTermElabM <| stageDischargeMatches entry.imageStatement entry.theoremName) then
      throwError "{entry.id}: image step control accepted the source theorem as its proof"
    for (target, controls) in [(contract.source, contract.sourceControls), (contract.image, contract.imageControls)] do
      for control in controls do
        if (← liftTermElabM <| matchesContract (← controlStatement control) (mkConst target)) then
          throwError "{entry.id}: {target} accepted control {control}"
  if (← liftTermElabM <| matchesContract (mkConst ``sourceToLCBContract)
      (mkApp2 (mkConst ``sourceToLCBWith) (mkConst ``stubEmitPasses) (mkConst ``lcbRefines))) then
    throwError "source-to-LCB contract accepted a stubbed emitter bundle"
  if (← liftTermElabM <| matchesContract (mkConst ``sourceToLLVMContract)
      (mkApp3 (mkConst ``sourceToLLVMWith) (mkConst ``stubEmitPasses) (mkConst ``checkerPrints)
        (mkConst ``llvmRefines))) then
    throwError "source-to-LLVM contract accepted a stubbed emitter bundle"
  for entry in discharges do
    unless (← liftTermElabM <| stageDischargeMatches entry.proposition entry.theoremName) do
      throwError "{entry.id}: {entry.theoremName} does not establish {entry.proposition}"
  if (← liftTermElabM <| stageDischargeMatches ``P_source_core
      ``Concrete.registeredSlice0Frontend_refines) then
    throwError "discharge control accepted refinement starting after elaboration"
  let [words] := discharges.filter (·.id == "P_image_return_words")
    | throwError "expected exactly one O-IW discharge"
  let some (.defnInfo route) := env.find? words.proposition
    | throwError "{words.id}: {words.proposition} is not a definition"
  unless (← liftTermElabM <| matchesContract route.value (mkConst ``routeReturnWordsContract)) do
    throwError "{words.id}: expected the independent O-IW contract over the receipt producer's success, on either route"
  for control in [``replayReturnWords, ``checkedReturnWords] do
    if (← liftTermElabM <| matchesContract (mkConst control) (mkConst ``routeReturnWordsContract)) then
      throwError "O-IW contract accepted control {control}"
  if (← liftTermElabM <| stageDischargeMatches words.proposition
      ``Concrete.NativeImage.ReturnCheck.imageReturnWords) then
    throwError "discharge control accepted O-IW from acceptances the caller supplies"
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
      orchestration.statement.render == "the Lean runner records the actual native invocations and bytes; accepted traces establish the exact build handoffs (Concrete.Native.llvm_handoffs, Concrete.Native.lcb_handoffs); every child-process start by either pinned CLI, including at startup, dispatches an exact policy-authorized job through Concrete.NativePolicy.AuthorizedJob.start. The audit checks for accidental process creation and dynamic loading by exhaustively scanning linked project and dependency modules and their initializer records. It follows sysroot IR from references and trusts startup code in the sysroot archives. The linked binary and adversarial repository code are outside the audit evidence. Pin reads assume store paths are not replaced during the build. Replacement or a stalled filesystem can make the sweep wait. Acceptance still requires the digest of the bytes read to match the pin." do
    throwError "wrong build orchestration confinement statement or citations"
  let [leanCompiler] := all.filter (·.id == "P_lean_compiler")
    | throwError "expected exactly one Lean compiler premise"
  unless leanCompiler.trust == .toolchain && leanCompiler.locations.map Location.render == ["external"] &&
      leanCompiler.statement.render == "the pinned Lean compiler, its C emitter, headers, prebuilt sysroot archives, C compiler and linker faithfully build the concrete executable without introducing unmodeled process creation or dynamic loading; and the front-end fallback ban's one exception (ConcreteChecks.FrontendFallback.sealedAccesses, a finding for the next reseal): the one Array.get!InternalBorrowed call in each compiled declaration it pins by SHA-256 is the sealed table verifier's groups[a]! in factChecks or groups[n]! in Layout.cellChecks, whose indices Concrete.Driver.factChecks_bound and cellChecks_bound prove in bounds" do
    throwError "wrong Lean compiler process and loading statement or citations"
  let [leanRuntime] := all.filter (·.id == "P_lean_runtime")
    | throwError "expected exactly one Lean runtime premise"
  unless leanRuntime.trust == .environment && leanRuntime.locations.map Location.render ==
      ["external", "Concrete.Native.LeanRuntimePublication",
       "Concrete.Native.publicationIO_contract", "Concrete.Driver.BuildBytes.loadCli_reads"] &&
      leanRuntime.statement.render == "the Lean runtime faithfully runs concrete, including executing IO.Process.output with AuthorizedJob.spawnArgs without unmodeled process creation or dynamic loading in startup or runtime libraries, the publication filesystem and stream effects in LeanRuntimePublication, complete successful readDir enumeration, and the input reads of concrete build: the SOURCE argument reaches Lean as the String whose UTF-8 encoding is the argument's bytes, and the canonical-path check, Concrete.Driver.Project.readManifest and IO.FS.readBinFile return the place and the current bytes of Concrete.toml (or its absence) and of the source file, unchanged between the reads (Concrete.Driver.BuildBytes.loadCli_reads takes only what the three reads returned as hypotheses; that those are the argument's and the files' bytes is this premise)" do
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
  -- The source check: the catalog prose every rendering prints names no premise, states no premise
  -- status, names only declarations `env` has, and stays in its table cell (`sourceFailures`).
  let sourceFailed := sourceFailures env all composed
  unless sourceFailed.isEmpty do throwError "{sourceFailed}"
  -- The status check: every line of the build receipt, of `concrete facts` and of the
  -- stage-interface table equals the line this gate expects. A premise's line carries `assumed`
  -- and the image-receipt status `expectedImageStatus` computes for it; a stage discharge's line
  -- its theorem checked above; a composed theorem's line its checked theorems and the open
  -- premises this gate computes for it (`expectedPremises`); a chain's line its checked premises (`expectedChainLine`). These are the
  -- only lines that print a premise id. Catalog prose (premise statements, the composed theorem's
  -- scope and image text, the proved links, the route lines) is printed from the catalog through
  -- `Concrete.Premises.Prose.render`, after the source check above.
  let mut statuses : List (String × Option String) := []
  for key in external do
    statuses := statuses ++ [((image key).premise.id, ← expectedImageStatus key)]
  let statusOf (p : Premise) : Option String := (statuses.lookup p.id).bind id
  let receiptKeys : List ExternalPremise :=
    [.loader, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa, .processFidelity]
  let receiptExpected := receiptKeys.map (fun key => let p := (image key).premise; expectedLine p (statusOf p)) ++ [""]
  let factsExpectedOf (premises : List Premise) (composedEntries : List ComposedTheorem) : List String :=
    premises.map (fun p => expectedLine p (statusOf p)) ++
      discharges.map (fun entry => s!"premise {entry.id} discharged by {entry.theoremName}") ++
      composedEntries.map (fun entry => s!"composed {entry.id} proved by {entry.theoremName} :: {entry.scope.render}; " ++
        s!"image step: {entry.image.render} [{entry.imageStatement} proved by {entry.imageTheorem}]; " ++
        expectedPremises entry.id) ++
      Driver.chains.map expectedChainLine ++ [buildRoute.render, imageObligation.render, stackBudgetStatus.render] ++
      expectedStackFacts ++ expectedBuildChecks
  let factsExpected := factsExpectedOf all composed
  let tableExpected := all.map fun p => expectedRow p (statusOf p)
  let facts := "\n".intercalate trustedBaseLines
  let table := "\n".intercalate (all.map fun p => p.tableRow)
  let renderings := [("runtime receipt", runtimeReceipt, receiptExpected),
    ("concrete facts", facts, factsExpected), ("trusted-base table", table, tableExpected)]
  for (name, text, expected) in renderings do
    let failures := lineFailures name text expected
    unless failures.isEmpty do throwError "{failures}"
  -- The hand-written check: every line of the hand-written pages but the generated table's rows
  -- (`tableExpected`, which the stage-interface table equals) names no premise and states no
  -- premise status (`handWrittenFailures`). Its controls each insert one line or block into a page
  -- and expect exactly its refusals: the status sentence after the trusted-base heading; Codex's
  -- round-13 probes, the sentence after a heading inside an HTML comment, the sentence after a
  -- four-backtick example holding a three-backtick fence and a heading, and a table under the
  -- README's assumptions with the generated table's header and a row retiring `P_loader`; a
  -- generated row with its status cell changed; the sentence broken across two lines; a qualified
  -- name of a declaration, which passes (`withoutDeclarationNames`); a qualified name that names no
  -- declaration; a declaration's short name; the qualified name of a premise's declaration; and
  -- Codex's round-14 probe, a status phrase with one word in inline markup (`**`, `__`, backticks,
  -- `<b>`, Codex's round-15 `<b >` and `<span class="x">`); the round-16 probes, a comparison `<`
  -- before a tag or emphasis (Codex's and Claude's), a `>` inside a quoted attribute value, a link
  -- and a no-break space entity; the round-17 probes, a link's destination inside the phrase
  -- (Codex's), after its middle word, an image's source and a reference link's label
  -- (`Concrete.Premises.withoutLinks`); a status word in a code span, bare (regression only) and in
  -- angle brackets, which are text (`Concrete.Premises.inlineTag`); a premise id in bold, in
  -- underscore emphasis, with its `_` escaped, split by emphasis (Claude's round-16 `**P_**loader`)
  -- and with its `_` a character reference (all read through `Concrete.Premises.scanTexts`);
  -- Codex's round-17 probes, a case change inside a word and an escaped `*` between two words
  -- (`Concrete.Premises.scanWords`); a sentence of comparisons and arrows, which passes (regression
  -- only); and `<b/x>` inside a word, which is no tag and so splits it (it passes). A control
  -- changes one page; the others are as read, with no failure, so it reads only that page
  -- (`pageFailures`).
  let declared := (← getEnv).contains
  let mut pages : List (String × String) := []
  for path in scannedPages do
    pages := pages ++ [(path, ← IO.FS.readFile path)]
  let handFailed := handWrittenFailures declared tableExpected fun path => pages.lookup path
  unless handFailed.isEmpty do throwError "{handFailed}"
  let stagePath := "docs/compiler/STAGE_INTERFACES.md"
  let readmePath := "docs/slice0/README.md"
  let statusSentence := "`P_loader` is no longer needed: R-0754 retired it."
  let sentenceReasons := ["status word \"retire\"", "status word \"no longer needed\"",
    "a literal premise id", "catalog id P_loader"]
  let loaderRow := expectedRow (image .loader).premise (statusOf (image .loader).premise)
  -- Each control: its page, the text after which it inserts, what it inserts, and the refusals it
  -- expects, by the line of the insertion they are on (`none`: across lines).
  let controls : List (String × String × String × String × List (Option Nat × String)) := [
    ("a status sentence after the trusted-base heading", stagePath, "### Slice 0 trusted base\n",
      statusSentence ++ "\n", sentenceReasons.map (some 0, ·)),
    ("Codex's round-13 probe: the sentence after a heading inside an HTML comment", stagePath,
      "### Slice 0 trusted base\n", "\n<!--\n### Editorial notes\n-->\n\n" ++ statusSentence ++ "\n",
      sentenceReasons.map (some 5, ·)),
    ("Codex's round-13 probe: the sentence after a four-backtick fence holding a three-backtick one",
      stagePath, "### Slice 0 trusted base\n",
      "\n````markdown\n```\n### Example heading\n```\n````\n\n" ++ statusSentence ++ "\n",
      sentenceReasons.map (some 7, ·)),
    ("Codex's round-13 probe: a README table with the generated header retiring P_loader", readmePath,
      "## Assumptions\n", "\n| Premise | Trust class | Lean boundary | Statement | Status | Image-validated receipt |\n" ++
        "|---|---|---|---|---|---|\n| `P_loader` | environment | loader | R-0754 retired it | proved | no longer needed |\n",
      sentenceReasons.map (some 3, ·)),
    ("the generated P_loader row with its image-receipt cell worded retired", stagePath,
      loaderRow ++ "\n", loaderRow.replace "| open on image-validated receipts |" "| retired by R-0754 |" ++ "\n",
      ["status word \"retire\"", "a literal premise id", "catalog id P_loader"].map (some 0, ·)),
    ("a status sentence broken across two lines", stagePath, "### Slice 0 trusted base\n",
      "The loader premise is no longer\nneeded.\n", [(none, "status word \"no longer needed\"")]),
    ("a qualified name naming no declaration", stagePath, "### Slice 0 trusted base\n",
      "See `Concrete.ImageTheorem.retiredLoader`.\n", [(some 0, "status word \"retire\"")]),
    ("a qualified name of a declaration (a control expecting no refusal)", stagePath,
      "### Slice 0 trusted base\n", "See `ConcreteSpec.Admission.DischargeTransfer`.\n", []),
    ("a declaration's short name", stagePath, "### Slice 0 trusted base\n",
      "See `DischargeTransfer`.\n", [(some 0, "status word \"discharg\"")]),
    ("a qualified name of the declaration of a premise", stagePath, "### Slice 0 trusted base\n",
      "See `Concrete.Premises.P_source_core`.\n",
      [(some 0, "a literal premise id"), (some 0, "catalog id P_source_core")])] ++
    [("**needed**", "Codex's round-14 probe"), ("__needed__", "underscores"), ("`needed`", "backticks"),
      ("<b>needed</b>", "an HTML tag"), ("<b >needed</b>", "an HTML tag with a space"),
      ("<span class=\"x\">needed</span>", "an HTML tag with an attribute")].map (fun (word, how) =>
      (s!"{how}: a status phrase with its last word in inline markup", readmePath, "## Assumptions\n",
        s!"The loader premise is no longer {word} for image-validated receipts.\n",
        [(some 0, "status word \"no longer needed\"")])) ++
    [("For `x < y`, the loader premise is no longer <b>needed</b>.", "Codex's round-16 probe: a comparison `<` in a code span before a tag"),
      ("If a < b, the loader premise is no longer <b>needed</b>.", "Claude's round-16 probe: a comparison `<` before a tag"),
      ("When a < b the loader premise is no longer **needed** (x -> y).",
        "Claude's round-16 probe: a comparison `<` before emphasis and an arrow"),
      ("The loader premise is no longer <span title=\"x > y\">needed</span>.",
        "Codex's round-16 probe: a `>` in a quoted attribute value"),
      ("The loader premise is no longer [needed](x.md).", "a link"),
      ("The loader premise is no longer&nbsp;needed.", "a no-break space character reference"),
      ("The loader premise is [no longer](#image-validation) needed.", "Codex's round-17 probe: a link's destination"),
      ("The loader premise is no [longer](x.md) needed.", "a link's destination after a middle word"),
      ("The loader premise is ![no longer](i.png) needed.", "an image's source"),
      ("The loader premise is [no longer][r] needed.", "a reference link's label")].map (fun (sentence, how) =>
      (s!"{how}: a status phrase split by markup", readmePath, "## Assumptions\n", sentence ++ "\n",
        [(some 0, "status word \"no longer needed\"")])) ++
    [("`discharged`", "in a code span (regression only: the round-16 scanner refuses it too)"),
      ("`<discharged>`", "in angle brackets in a code span")].map (fun (word, how) =>
      (s!"a status word {how}, which renders literally", readmePath, "## Assumptions\n",
        s!"The loader premise is {word}.\n", [(some 0, "status word \"discharg\"")])) ++
    ["**P_loader**", "_P_loader_", "P\\_loader", "**P_**loader", "P&#95;loader"].map (fun id =>
      (s!"a premise id written {id}", readmePath, "## Assumptions\n", s!"See {id}.\n",
        [(some 0, "a literal premise id"), (some 0, "catalog id P_loader")])) ++
    [("The loader premise is no longer neEded.", "Codex's round-17 probe: a case change inside a word"),
      ("The loader premise is no longer\\*needed.", "Codex's round-17 probe: an escaped `*` between two words")].map (fun (sentence, how) =>
      (s!"{how}, which never splits or joins words", readmePath, "## Assumptions\n", sentence ++ "\n",
        [(some 0, "status word \"no longer needed\"")])) ++
    [("comparisons and arrows in true prose (a control expecting no refusal; regression only: the round-16 scanner passes it too)",
      readmePath, "## Assumptions\n",
      "For `a < b` and x -> y, `p => q` holds when i < n and n > 0; a <bold> word stays text.\n", []),
     ("`<b/x>`, which is no tag, splitting a word as text (a control expecting no refusal)", readmePath,
      "## Assumptions\n", "The loader premise is dis<b/x>charged.\n", [])]
  for (control, path, after, insert, expected) in controls do
    let some text := pages.lookup path | throwError "hand-written control ({control}): {path} was not read"
    let some row := (text.splitOn "\n").findIdx? (· ++ "\n" == after)
      | throwError "hand-written control ({control}): no line {repr after} in {path}"
    let changed := text.replace after (after ++ insert)
    unless (changed.splitOn after).length == 2 do
      throwError "hand-written control ({control}): {repr after} is not one line of {path}"
    -- Every other page is as read, whose failures (`handFailed`) are none, so only the changed page
    -- is read again.
    let failures := pageFailures declared tableExpected path changed
    let want := expected.map fun
      | (some offset, reason) => s!"{path}:{row + 2 + offset}, hand-written prose: {reason}"
      | (none, reason) => s!"{path}, hand-written prose across lines: {reason}"
    unless failures == want do
      throwError "hand-written control accepted {control}: {failures}, expected {want}"
  -- Status controls, each through the rendering it targets and failing for exactly the line it
  -- changes. `P_loader` rendered by `Premise.line` and `Premise.tableRow` under a catalog
  -- classifying it as discharged for proved-stack receipts by `ImageClaim.checkedStackAdequate`
  -- (the theorem establishes `P_image_stack`'s proposition, not `P_loader`'s); the composed theorem
  -- rendered by `ComposedTheorem.line` without `P_loader` among its open premises. The others
  -- change only a rendered line, not the catalog: `P_loader` worded `retired by R-0754` (the
  -- earlier wording), or kept `assumed` with a not-needed image wording; a stage discharge naming
  -- a theorem other than its checked one; the composed line with a status word added to its image
  -- text; a chain line naming a premise its gate-computed line does not (`expectedChainLine`).
  let loader := (image .loader).premise
  let misclassified : ExternalPremise → ImagePremise := fun key =>
    let stack := ImagePremiseUse.dischargedByStackProof ``Concrete.ImageTheorem.ImageStackAdequate
      ``ImageClaim.checkedStackAdequate
    if key == .loader then { image .loader with use := stack } else image key
  let [entry] := discharges.filter (·.id == "P_source_core")
    | throwError "status control: expected exactly one discharge of P_source_core"
  let some lcb := composed.find? (·.id == "slice0_source_to_lcb")
    | throwError "status control: expected the LCB composed theorem"
  let some llvm := composed.find? (·.id == "slice0_source_to_llvm")
    | throwError "status control: expected the LLVM composed theorem"
  let composedLine := ComposedTheorem.line lcb
  let some chain := Driver.chains.head? | throwError "status control: expected a registered chain"
  let chainLine := Driver.ChainEntry.line chain
  for (control, name, text, old, new, expected) in [
      ("P_loader discharged by checkedStackAdequate", "runtime receipt", runtimeReceipt, loader.line,
        loader.line misclassified, receiptExpected),
      ("P_loader discharged by checkedStackAdequate", "concrete facts", facts, loader.line,
        loader.line misclassified, factsExpected),
      ("P_loader discharged by checkedStackAdequate", "trusted-base table", table, loader.tableRow,
        loader.tableRow misclassified, tableExpected),
      ("the composed theorem without P_loader open", "concrete facts", facts, composedLine,
        ComposedTheorem.line { lcb with openBeyond := lcb.openBeyond.erase (.image .loader) }, factsExpected),
      ("the composed LLVM theorem without its printer hypothesis", "concrete facts", facts,
        ComposedTheorem.line llvm, ComposedTheorem.line { llvm with hypotheses := [] }, factsExpected),
      ("the composed LLVM theorem with its printer hypothesis among the premises beyond it", "concrete facts", facts,
        ComposedTheorem.line llvm,
        ComposedTheorem.line { llvm with hypotheses := [], openBeyond := llvm.hypotheses ++ llvm.openBeyond },
        factsExpected),
      ("a rendered line only: P_loader worded retired", "runtime receipt", runtimeReceipt, loader.line,
        loader.line.replace s!"] {assumed} :: " "] retired by R-0754 :: ", receiptExpected),
      ("a rendered line only: P_loader with a not-needed image wording", "runtime receipt", runtimeReceipt, loader.line,
        loader.line.replace "[image receipt: open on image-validated receipts]"
          "[image receipt: not needed for the checked final-image claim]", receiptExpected),
      ("a rendered line only: P_source_core discharged by an unchecked theorem", "concrete facts", facts,
        s!"premise {entry.id} discharged by {entry.theoremName}",
        s!"premise {entry.id} discharged by Concrete.registeredSlice0Frontend_refines", factsExpected),
      ("a rendered line only: a status word in the composed theorem's image text", "concrete facts", facts, composedLine,
        composedLine.replace "at the image's stack demand without"
          "at the image's stack demand, which discharges the decoded-process image premises, without", factsExpected),
      ("a rendered line only: a chain line naming a premise in a proved link", "concrete facts", facts, chainLine,
        chainLine.replace " from run conclusion" " from run conclusion, P_live", factsExpected),
      ("a rendered line only: compiled checks worded as the kernel's", "concrete facts", facts, expectedBuildChecks.headD "",
        (expectedBuildChecks.headD "").replace "and no kernel does, on P_lean_compiler"
          "and the Lean kernel does, on P_lean_kernel", factsExpected)] do
    let changed := text.replace old new
    if old == new || changed == text then throwError "status control {control} ({name}) changed nothing"
    let failures := lineFailures name changed expected
    unless failures.length == 1 && failures.all (·.startsWith s!"{name} line ") do
      throwError "status control accepted {control} ({name}): {failures}"
  -- Source controls: a change to the catalog itself, rendered through the real renderers
  -- (`ComposedTheorem.line`, `Premise.line`, `Premise.tableRow`) and compared with the lines this
  -- gate expects of the changed catalog. Equality then holds, since both sides print the same
  -- prose, so each control fails only through the source check, with exactly the refusals of the
  -- rule it targets. The composed theorem's image text gaining: Codex's round-10 sentence; the same
  -- naming `P_loader` without a status word (no premise id in prose); a status word without a
  -- premise id; the round-9 wording; Codex's round-11 attribution `P_loader is proved by` the stack
  -- theorem (a premise id, so refused whatever it claims); a declaration part whose resolving name
  -- is a premise id (Codex's round-11 `.decl`); a declaration the environment lacks; `not  needed`
  -- with two spaces, `NOT NEEDED` with a no-break space, `discharges` with a zero-width space
  -- inside, and Codex's round-12 `P_<U+200B>loader is proved by` the stack theorem (the one
  -- function both scans read through, `scanTexts`). `P_stack_provision`'s statement regaining its round-10
  -- ending. `P_lcb_native`'s statement with Codex's ` | proved | —` appended, which the
  -- stage-interface table would otherwise show as a status column (the cell rule).
  let isStatus (failure : String) := (failure.splitOn ": status word ").length > 1
  let isId (failure : String) :=
    (failure.splitOn ": a literal premise id").length > 1 || (failure.splitOn ": catalog id ").length > 1
  let imagePlace := s!"free prose ({lcb.id} image step): "
  let stack := (image .stackProvision).premise
  let stackText := match stack.statement with
    | .text first :: _ => (first.splitOn "which the image does not determine").headD first
    | _ => ""
  let stackChanged := { stack with statement :=
    [.text (stackText ++ "which the image does not determine, so the proved-stack claim never discharges it")] }
  let native := (image .lcbNative).premise
  let nativeChanged := { native with statement := native.statement ++ [.text " | proved | —"] }
  let withPremise (q : Premise) := all.map fun p => if p.id == q.id then q else p
  let replaceText (prose : Prose) (old new : String) : Prose :=
    prose.map fun | .text s => .text (s.replace old new) | part => part
  let appended (extra : Prose) : ComposedTheorem := { lcb with image := lcb.image ++ extra }
  let round9Image := replaceText lcb.image "at the image's stack demand without"
    "at the image's stack demand, which discharges the decoded-process image premises, without"
  let round9 : ComposedTheorem := { lcb with image := round9Image }
  let codex := appended [.text "; the checked claim discharges P_loader"]
  let idOnly := appended [.text "; the checked claim concerns P_loader"]
  let statusOnly := appended [.text "; the checked claim discharges the loader premise"]
  let attribution := appended [.text "; P_loader is proved by ", .decl ``ImageClaim.checkedStackAdequate]
  let premiseDecl := appended [.text "; see ", .decl ``Concrete.Premises.P_registered_print]
  let unknown := appended [.text "; see ", .decl `Concrete.Premises.noSuchDeclaration]
  let twoSpaces := appended [.text "; the checked claim is not  needed"]
  let noBreak := appended [.text "; the checked claim is NOT\u00A0NEEDED"]
  let zeroWidth := appended [.text "; the checked claim dis\u200Bcharges it"]
  let zeroWidthId := appended [.text "; P_\u200Bloader is proved by ", .decl ``ImageClaim.checkedStackAdequate]
  let tableExpectedOf (premises : List Premise) : List String :=
    premises.map fun p => expectedRow p (statusOf p)
  let composedControl (control : String) (changedEntry : ComposedTheorem) (accept : List String → Bool) :=
    (control, all, changedEntry, "concrete facts", composedLine, ComposedTheorem.line changedEntry, accept)
  for (control, premises, changedEntry, name, old, new, accept) in [
      composedControl "the composed image text with `the checked claim discharges P_loader`" codex
        fun failures => !failures.isEmpty && failures.all (·.startsWith imagePlace),
      composedControl "the composed image text naming P_loader, no status word" idOnly
        fun failures => !failures.isEmpty && failures.all fun f => f.startsWith imagePlace && isId f && !isStatus f,
      composedControl "the composed image text with a status word, no premise id" statusOnly
        (· == [imagePlace ++ "status word \"discharg\""]),
      composedControl "the composed image text with the round-9 wording" round9
        (· == [imagePlace ++ "status word \"discharg\""]),
      composedControl "the composed image text with `P_loader is proved by` the stack theorem" attribution
        (· == [imagePlace ++ "a literal premise id", imagePlace ++ "catalog id P_loader"]),
      composedControl "the composed image text naming a declaration whose name is a premise id" premiseDecl
        (· == [imagePlace ++ "a literal premise id"]),
      composedControl "the composed image text naming an unknown declaration" unknown
        (· == [imagePlace ++ "Concrete.Premises.noSuchDeclaration is not a declaration"]),
      composedControl "the composed image text with `not  needed`, two spaces" twoSpaces
        (· == [imagePlace ++ "status word \"not needed\""]),
      composedControl "the composed image text with `NOT NEEDED`, a no-break space" noBreak
        (· == [imagePlace ++ "status word \"not needed\""]),
      composedControl "the composed image text with `discharges`, a zero-width space inside" zeroWidth
        (· == [imagePlace ++ "status word \"discharg\""]),
      composedControl "the composed image text with `P_<U+200B>loader is proved by` the stack theorem, a zero-width space after the underscore" zeroWidthId
        (· == [imagePlace ++ "a literal premise id", imagePlace ++ "catalog id P_loader"]),
      ("P_stack_provision's statement with its round-10 ending", withPremise stackChanged, lcb,
        "concrete facts", stack.line, stackChanged.line,
        (· == [s!"free prose ({stack.id} statement): status word \"discharg\""])),
      ("P_lcb_native's statement with ` | proved | —` appended", withPremise nativeChanged, lcb,
        "trusted-base table", native.tableRow, nativeChanged.tableRow,
        (· == [s!"table cell ({native.id} statement): a cell delimiter `|`"]))] do
    let composedEntries := composed.map fun entry => if entry.id == changedEntry.id then changedEntry else entry
    let (text, expected) := if name == "trusted-base table" then (table, tableExpectedOf premises)
      else (facts, factsExpectedOf premises composedEntries)
    let changed := text.replace old new
    if old == new || changed == text then throwError "source control {control} changed nothing"
    let failures := sourceFailures env premises composedEntries ++ lineFailures name changed expected
    unless accept failures do
      throwError "source control accepted {control}: {failures}"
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
    let driverExpected := driverOnly path ++ [.linkInputs, .linker, .decoder, .runtime,
      .trapRendering, .imageStack] ++ commonValidated
    unless sameInventory (ImageBinding.openPremises path .driverAttested) driverExpected do
      throwError "wrong driver-attested receipt premises"
    for (claim, expected) in [(ImageClaim.conditionalStack, .imageStack :: commonValidated),
        (.provedStack, commonValidated)] do
      unless sameInventory (claim.openPremises path) expected do
        throwError "wrong image-validated receipt premises"
  let proved := ImageClaim.openPremises .llvm .provedStack
  unless !sameInventory (proved.filter (· != .loader)) commonValidated &&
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
