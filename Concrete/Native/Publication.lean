import Concrete.PremiseCatalog

open System

namespace Concrete.Native.Publication

/-- A directory listing obtained without following the listed entries' symlinks. -/
structure Entry where
  name : String
  regular : Bool
  deriving DecidableEq

abbrev Inventory := List String

/-- A character a published file name may contain: a lowercase ASCII letter, a digit, `.`, `_` or
`-`. -/
def NameChar (c : Char) : Bool :=
  ('a' ≤ c && c ≤ 'z') || ('0' ≤ c && c ≤ '9') || c == '.' || c == '_' || c == '-'

/-- A published file name: one nonempty path component of `NameChar`s not starting with `.`. So
it is never empty, `.` or `..`, never contains `/` (no subdirectory, absolute path or `./` alias)
or NUL, and two distinct names never denote one entry, even on a file system that folds case or
normalizes Unicode. Replay reads a published directory only by such names, which the backend's
publication layout fixes, never by names read from evidence (`Concrete.Evidence.Codecs`). -/
def SafeName (name : String) : Bool :=
  match name.toList with
  | [] => false
  | c :: rest => c != '.' && NameChar c && rest.all NameChar

/-- The expected inventory is of safe, distinct names, every entry is a regular file, and the
entries' names are the expected names. -/
def validate (expected : Inventory) (actual : List Entry) : Bool :=
  expected.all SafeName && decide expected.Nodup && actual.all (·.regular) &&
    expected.mergeSort == (actual.map (·.name)).mergeSort

theorem validate_inventory {expected : Inventory} {actual : List Entry}
    (valid : validate expected actual = true) :
    (∀ entry ∈ actual, entry.regular = true) ∧ (actual.map (·.name)).Perm expected := by
  simp only [validate, Bool.and_eq_true, List.all_eq_true, beq_iff_eq] at valid
  exact ⟨valid.1.2, (List.mergeSort_perm _ _).symm.trans
    (valid.2 ▸ List.mergeSort_perm _ _)⟩

/-- A validated inventory names only safe, distinct files. -/
theorem validate_safe {expected : Inventory} {actual : List Entry}
    (valid : validate expected actual = true) :
    (∀ name ∈ expected, SafeName name = true) ∧ expected.Nodup := by
  simp only [validate, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at valid
  exact ⟨valid.1.1.1, valid.1.1.2⟩

-- The names of the registered plans are safe; empty, `.`, `..`, `/`, NUL, uppercase and
-- non-ASCII names are not.
example : ["component.ll", "launcher.ll", "component.o", "llvm.exe", "lcb_body.s", "lcb_rt.ssa",
    "lcb_rt.s", "lcb.exe", "llvm.link.sha256", "lcb.trace", "runtime-premises.txt"].all SafeName := by
  decide
example : ["", ".", "..", "../outside", "./lcb.trace", "a/b", "/abs", "a\x00b", "LCB.exe",
    "lcb.exé", ".hidden"].all (fun n => !SafeName n) := by decide
-- A repeated name is refused even when the listing matches.
example : validate ["lcb.trace", "lcb.trace"] [⟨"lcb.trace", true⟩, ⟨"lcb.trace", true⟩] = false := by
  decide
example : validate ["lcb.trace"] [⟨"lcb.trace", true⟩] = true := by decide +kernel

/-- The accepted producer's inventory and the records that still need writing. -/
structure Prepared where
  inventory : Inventory
  records : List (FilePath × ByteArray)

/-- The transaction's effects. Allocation may create missing parent directories. A failed
allocation owns no stage. Prepare runs the producer in the owned stage. The records are written
before the transaction reads back the inventory. -/
structure Ops (m : Type → Type) (ε : Type) where
  occupied : FilePath → Option FilePath → m (Except ε Bool)
  allocate : FilePath → m (Except ε FilePath)
  prepare : FilePath → m (Except ε Prepared)
  write : FilePath → List (FilePath × ByteArray) → m (Except ε Unit)
  inspect : FilePath → m (Except ε (List Entry))
  flush : FilePath → m (Except ε Unit)
  rename : FilePath → FilePath → m (Except ε Unit)
  remove : FilePath → m (Except ε Unit)

/-- Interpret each primitive action with an external execution model. -/
def Ops.interpret {m n : Type → Type} {ε : Type} (ops : Ops m ε)
    (execute : {α : Type} → m α → n α) : Ops n ε where
  occupied path stage := execute (ops.occupied path stage)
  allocate path := execute (ops.allocate path)
  prepare stage := execute (ops.prepare stage)
  write stage records := execute (ops.write stage records)
  inspect stage := execute (ops.inspect stage)
  flush stage := execute (ops.flush stage)
  rename stage destination := execute (ops.rename stage destination)
  remove stage := execute (ops.remove stage)

inductive Cleanup (ε : Type) where
  | unallocated
  | removed (stage : FilePath)
  | failed (stage : FilePath) (error : ε)

inductive Outcome (ε : Type) where
  | published (inventory : Inventory)
  | refused (primary : ε) (cleanup : Cleanup ε := .unallocated)

def requireAbsent {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied : ε) (destination : FilePath) (stage : Option FilePath) :
    ExceptT ε m Unit := do
  if ← ExceptT.mk (ops.occupied destination stage) then throw occupied

/-- Under `P_output_directory_exclusive` the checked path still resolves to its absent
destination when the runtime executes the rename. -/
def publishNew {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied : ε) (stage destination : FilePath) : ExceptT ε m Unit := do
  requireAbsent ops occupied destination (some stage)
  ExceptT.mk (ops.rename stage destination)

private def prepareStage {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (stage : FilePath) : ExceptT ε m Inventory := do
  let prepared ← ExceptT.mk (ops.prepare stage)
  ExceptT.mk (ops.write stage prepared.records)
  return prepared.inventory

/-- Prepare and publish an owned stage. `P_output_directory_exclusive` protects the
validated entries until rename and the owned path during cleanup. -/
def commit {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied invalid : ε) (stage destination : FilePath) :
    ExceptT ε m Inventory := do
  let expected ← prepareStage ops stage
  let actual ← ExceptT.mk (ops.inspect stage)
  if validate expected actual then
    ExceptT.mk (ops.flush stage)
    publishNew ops occupied stage destination
    return expected
  else
    throw invalid

/-- Keep the original refusal even when cleanup leaves a remainder. -/
def finishRefusal {ε : Type} (primary : ε) (stage : FilePath) :
    Except ε Unit → Outcome ε
  | .ok () => .refused primary (.removed stage)
  | .error cleanup => .refused primary (.failed stage cleanup)

theorem finishRefusal_primary {ε : Type} (primary : ε) (stage : FilePath)
    (result : Except ε Unit) :
    ∃ cleanup, finishRefusal primary stage result = .refused primary cleanup := by
  cases result <;> exact ⟨_, rfl⟩

/-- The acquisition prefix shared by the transaction and its execution window. -/
def acquire {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied : ε) (destination : FilePath) : ExceptT ε m FilePath := do
  requireAbsent ops occupied destination none
  ExceptT.mk (ops.allocate destination)

/-- The shared publication transaction. The acquired path is passed to every later operation. -/
def transaction {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied invalid : ε) (destination : FilePath) : m (Outcome ε) := do
  match ← (acquire ops occupied destination).run with
  | .error primary => return .refused primary
  | .ok stage =>
    match ← (commit ops occupied invalid stage destination).run with
    | .ok inventory => return .published inventory
    | .error primary => return finishRefusal primary stage (← ops.remove stage)

/-! The filesystem observations below interpret the operations of the transaction above.
The runtime premise supplies the operation effects and exclusivity lets those effects compose
on the resolved paths, even if unrelated paths change. -/

inductive Node where
  | directory (children : List (String × Node))
  | file (contents : ByteArray)
  | symlink (target : FilePath)
  | other

def entries (children : List (String × Node)) : List Entry :=
  children.map fun (name, node) =>
    ⟨name, match node with | .file _ => true | _ => false⟩

abbrev Filesystem := FilePath → Option Node

abbrev components := Premises.outputPathComponents

def Beneath (root path : FilePath) : Prop := components root <+: components path

/-- Paths in the resolved namespace, with no shared subtree. On a filesystem with aliases
the interpreter must use entry identities consistent with lookup, as required by exclusivity. -/
def Separate (stage destination : FilePath) : Prop :=
  ¬ Beneath stage destination ∧ ¬ Beneath destination stage

/-- The complete observation window starts before destination resolution. Acquisition
records the actual owned entry and the point at which protection of that entry starts. -/
structure Window where
  changed : Nat → FilePath → Prop
  acquired : Option (FilePath × Nat)
  resolveStart : Nat
  finish : Nat

def Window.Exclusive (window : Window) (destination : FilePath) : Prop :=
  Premises.P_output_directory_exclusive window.changed destination window.acquired
    window.resolveStart window.finish

/-- The interpreter records the exclusive mkdir event in the successful allocator's
resulting state. The pre-mkdir snapshot precedes the protection on the new stage. -/
structure Acquisition where
  time : Nat
  beforeCreate : Filesystem

/-- Observe one run. The interpreter records the successful mkdir event,
including when earlier candidate names were occupied. Evaluation of the acquisition
prefix observes the same StateM transition used by the transaction. -/
def executionWindow {ε World : Type} (ops : Ops (StateM World) ε)
    (changed : Nat → FilePath → Prop) (time : World → Nat) (created : World → Acquisition)
    (occupied invalid : ε) (destination : FilePath) (before resolved : World) : Window :=
  let opened := (acquire ops occupied destination).run.run resolved
  { changed
    acquired := opened.1.toOption.map fun stage => (stage, (created opened.2).time)
    resolveStart := time before
    finish := time ((transaction ops occupied invalid destination).run resolved).2 }

def Ready {World : Type} (view : World → Filesystem) (active : World → Option FilePath → Prop)
    (destination stage : FilePath) (before : World) : Prop :=
  view before destination = none ∧ (∃ children, view before stage = some (.directory children)) ∧
    active before (some stage)

/-- The operation contracts apply at active states of the protected execution. The
interpreter marks entry before allocation with none and thereafter marks states with the
path acquired by that call. Laws preserve the active state and stage through each
nonterminal operation.

* Occupancy uses lstat on the destination entry, so dangling symlinks count as occupied.
* Allocation creates missing ancestors and exclusively creates an empty directory in the
  resolved parent. A successful allocation records the stage and observes absence at the
  successful mkdir, even if the name was occupied earlier in the call. A failed allocation
  has acquired no stage. The allocator never creates the destination or a directory below it.
* Prepare runs the authorized build producer with stage-local paths. The native-tool
  orchestration premise confines its changes to the owned directory. Record writing checks
  each name is a single child and exclusively creates the file there.
* Inspection reads directory entries and uses lstat on each child. The acquired root is a
  directory. Completeness of a successful listing is an explicit runtime condition:
  Lean 4.35's POSIX readDir stops on a null readdir result without distinguishing an
  enumeration error from end of directory (lean4/src/runtime/io.cpp, lines 1076–1097).
* Receipt IO writes inherited stdout and can read a control acknowledgement from stdin.
  At this point the destination is absent. The handles predate acquisition, and the pinned
  producer creates the stage artifacts as new files, so stdout cannot alias an artifact.
* POSIX rename of the owned directory to an absent sibling moves the tree in one operation.
  On error the destination stays absent. This assumes the local POSIX/Darwin filesystem
  behavior, including that the syscall does not report failure after a successful rename.
* Lean removeDirAll walks the owned directory, uses lstat to distinguish subdirectories
  from symlinks, unlinks children and removes the directory last. On failure it may have
  removed a subset. It creates no entries. The destination lies outside that subtree. -/
structure Contracts {ε World : Type} (ops : Ops (StateM World) ε) (view : World → Filesystem)
    (active : World → Option FilePath → Prop) (created : World → Acquisition) (destination : FilePath) : Prop where
  occupied : ∀ stage before, active before stage →
    let (result, after) := (ops.occupied destination stage).run before
    view after destination = view before destination ∧
      (∀ owned ∈ stage, view after owned = view before owned) ∧
      (∀ present, result = .ok present → (present = true ↔ view before destination ≠ none)) ∧
      active after stage
  allocate : ∀ before, active before none → view before destination = none →
    let (result, after) := (ops.allocate destination).run before
    view after destination = none ∧
      (∀ stage, result = .ok stage → Separate stage destination ∧
        (created after).beforeCreate stage = none ∧ view after stage = some (.directory []) ∧
        active after (some stage))
  prepare : ∀ stage before, Separate stage destination → Ready view active destination stage before →
    Ready view active destination stage ((ops.prepare stage).run before).2
  write : ∀ stage records before, Separate stage destination → Ready view active destination stage before →
    Ready view active destination stage ((ops.write stage records).run before).2
  inspect : ∀ stage before, Ready view active destination stage before →
    Ready view active destination stage ((ops.inspect stage).run before).2
  enumerationComplete : ∀ stage before, Ready view active destination stage before →
    let (result, after) := (ops.inspect stage).run before
    ∀ actual, result = .ok actual →
      ∃ children, actual = entries children ∧ view after stage = some (.directory children)
  flush : ∀ stage before, Ready view active destination stage before →
    view ((ops.flush stage).run before).2 destination = view before destination ∧
    view ((ops.flush stage).run before).2 stage = view before stage ∧
    active ((ops.flush stage).run before).2 (some stage)
  rename : ∀ stage before, Separate stage destination → Ready view active destination stage before →
    let (result, after) := (ops.rename stage destination).run before
    match result with
    | .ok () => view after destination = view before stage ∧
        ∀ path, Beneath stage path → view after path = none
    | .error _ => Ready view active destination stage after
  remove : ∀ stage before, Separate stage destination → Ready view active destination stage before →
    let (result, after) := (ops.remove stage).run before
    view after destination = view before destination ∧
      (∀ path, Beneath stage path → view after path ≠ none → view before path ≠ none) ∧
      (result = .ok () → ∀ path, Beneath stage path → view after path = none)

theorem separate_not_beneath {stage destination : FilePath}
    (separate : Separate stage destination) : ¬ Beneath stage destination := separate.1

private theorem run_bind {ε α β World : Type} (operation : ExceptT ε (StateM World) α)
    (next : α → ExceptT ε (StateM World) β) (before : World) :
    (operation >>= next).run.run before =
      (let (result, after) := operation.run.run before
       match result with
       | .error e => (.error e, after)
       | .ok value => (next value).run.run after) := by
  change (match operation.run.run before with
    | (result, after) => (ExceptT.bindCont next result).run after) = _
  cases operation.run.run before with
  | mk result after => cases result <;> rfl

private theorem run_mk {ε α World : Type} (operation : StateM World (Except ε α))
    (before : World) : (ExceptT.mk operation).run.run before = operation.run before := rfl

private theorem requireAbsent_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {active : World → Option FilePath → Prop}
    {created : World → Acquisition}
    {destination : FilePath} (laws : Contracts ops view active created destination) (occupied : ε)
    (stage : Option FilePath) (before : World) (inScope : active before stage) :
    let (result, after) := (requireAbsent ops occupied destination stage).run.run before
    view after destination = view before destination ∧ (∀ owned ∈ stage, view after owned = view before owned) ∧
      (result = .ok () → view after destination = none) ∧ active after stage := by
  have effect := laws.occupied stage before inScope
  unfold requireAbsent
  rw [run_bind, run_mk]
  cases h : (ops.occupied destination stage).run before with
  | mk result after =>
    rw [h] at effect
    obtain ⟨dest, owned, present, scopedAfter⟩ := effect
    cases result with
    | error e => exact ⟨dest, owned, (fun impossible => nomatch impossible), scopedAfter⟩
    | ok value =>
      cases value with
      | false => exact ⟨dest, owned, (fun _ => dest.trans (by simpa using present)), scopedAfter⟩
      | true => exact ⟨dest, owned, (fun impossible => nomatch impossible), scopedAfter⟩

private theorem publishNew_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {active : World → Option FilePath → Prop}
    {created : World → Acquisition}
    {destination : FilePath} (laws : Contracts ops view active created destination) (occupied : ε)
    (stage : FilePath) (before : World) (separate : Separate stage destination)
    (ready : Ready view active destination stage before) :
    let (result, after) := (publishNew ops occupied stage destination).run.run before
    match result with
    | .ok () => view after destination = view before stage ∧ (∀ path, Beneath stage path → view after path = none)
    | .error _ => Ready view active destination stage after := by
  have check := requireAbsent_contract laws occupied (some stage) before ready.2.2
  unfold publishNew
  rw [run_bind]
  cases h : (requireAbsent ops occupied destination (some stage)).run.run before with
  | mk result after =>
    rw [h] at check
    obtain ⟨dest, owned, _, scopedAfter⟩ := check
    have stageView := owned stage (by simp)
    have readyAfter : Ready view active destination stage after :=
      ⟨dest.trans ready.1, stageView.symm ▸ ready.2.1, scopedAfter⟩
    cases result with
    | error _ => exact readyAfter
    | ok value =>
      cases value
      have renamed := laws.rename stage after separate readyAfter
      dsimp only
      rw [run_mk]
      cases hr : (ops.rename stage destination).run after with
      | mk outcome final =>
        rw [hr] at renamed
        cases outcome with
        | error _ => exact renamed
        | ok value =>
          cases value
          exact ⟨renamed.1.trans (owned stage (by simp)), renamed.2⟩

private theorem prepareStage_ready {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {active : World → Option FilePath → Prop}
    {created : World → Acquisition} {destination : FilePath} (laws : Contracts ops view active created destination)
    (stage : FilePath) (before : World) (separate : Separate stage destination)
    (ready : Ready view active destination stage before) :
    Ready view active destination stage ((prepareStage ops stage).run.run before).2 := by
  have prepared := laws.prepare stage before separate ready
  unfold prepareStage
  rw [run_bind, run_mk]
  cases hp : (ops.prepare stage).run before with
  | mk result built =>
    rw [hp] at prepared
    cases result with
    | error _ => exact prepared
    | ok pending =>
      dsimp only
      rw [run_bind, run_mk]
      have written := laws.write stage pending.records built separate prepared
      cases hw : (ops.write stage pending.records).run built with
      | mk result recorded =>
        rw [hw] at written
        cases result <;> exact written

/-- On success the inventory is the producer's inventory up to permutation, all entries
are regular, the exact inspected directory is at the destination, and the stage is gone.
On failure the destination is unchanged. -/
def CommitPost {ε World : Type} (view : World → Filesystem) (active : World → Option FilePath → Prop)
    (destination stage : FilePath) (result : Except ε Inventory) (after : World) : Prop :=
  match result with
  | .ok inventory => ∃ children, validate inventory (entries children) = true ∧
      view after destination = some (.directory children) ∧
      (∀ path, Beneath stage path → view after path = none)
  | .error _ => Ready view active destination stage after

theorem commit_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {active : World → Option FilePath → Prop}
    {created : World → Acquisition}
    {destination : FilePath} (laws : Contracts ops view active created destination) (occupied invalid : ε)
    (stage : FilePath) (before : World) (separate : Separate stage destination)
    (ready : Ready view active destination stage before) :
    let (result, after) := (commit ops occupied invalid stage destination).run.run before
    CommitPost view active destination stage result after := by
  have prep := prepareStage_ready laws stage before separate ready
  unfold commit
  rw [run_bind]
  cases hp : (prepareStage ops stage).run.run before with
  | mk prepared built =>
    rw [hp] at prep
    cases prepared with
    | error e => exact prep
    | ok expected =>
      dsimp only
      rw [run_bind, run_mk]
      have inspectedReady := laws.inspect stage built prep
      have inventory := laws.enumerationComplete stage built prep
      cases hi : (ops.inspect stage).run built with
      | mk inspected listed =>
        rw [hi] at inspectedReady inventory
        cases inspected with
        | error e => exact inspectedReady
        | ok actual =>
          dsimp only
          cases valid : validate expected actual with
          | false => exact inspectedReady
          | true =>
            simp only [ite_true]
            rw [run_bind, run_mk]
            have flushed := laws.flush stage listed inspectedReady
            cases hf : (ops.flush stage).run listed with
            | mk result next =>
              rw [hf] at flushed
              obtain ⟨flushedDest, flushedStage, flushedActive⟩ := flushed
              have flushedReady : Ready view active destination stage next :=
                ⟨flushedDest.trans inspectedReady.1, flushedStage.symm ▸ inspectedReady.2.1, flushedActive⟩
              cases result with
              | error e => exact flushedReady
              | ok _ =>
                dsimp only
                rw [run_bind]
                have published := publishNew_contract laws occupied stage next separate flushedReady
                cases hr : (publishNew ops occupied stage destination).run.run next with
                | mk result final =>
                  rw [hr] at published
                  cases result with
                  | error e => exact published
                  | ok value =>
                    cases value
                    have ⟨dest, gone⟩ := published
                    obtain ⟨children, rfl, tree⟩ := inventory actual rfl
                    exact ⟨children, valid, dest.trans (flushedStage.trans tree), gone⟩

/-- A successful transaction moves exactly the validated directory. On refusal the
destination is unchanged. Successful cleanup removes the owned stage. Failed cleanup
reports the stage and its error alongside the original refusal and allows a partial remainder. -/
def TransactionPost {ε : Type} (destination : FilePath) (before : Filesystem)
    (result : Outcome ε) (after : Filesystem) : Prop :=
  match result with
  | .published inventory =>
    ∃ stage children, before destination = none ∧ Separate stage destination ∧
      validate inventory (entries children) = true ∧ after destination = some (.directory children) ∧
      (∀ path, Beneath stage path → after path = none)
  | .refused _ cleanup =>
    after destination = before destination ∧
      match cleanup with
      | .unallocated => True
      | .removed stage => Separate stage destination ∧ (∀ path, Beneath stage path → after path = none)
      | .failed stage _ => Separate stage destination

/-- The postcondition observes only the destination in the initial filesystem. -/
theorem TransactionPost.withBefore {ε : Type} {destination : FilePath}
    {before observed after : Filesystem} {result : Outcome ε}
    (same : observed destination = before destination) (post : TransactionPost destination observed result after) :
    TransactionPost destination before result after := by
  cases result <;> simpa only [TransactionPost, same] using post

private theorem run_state_bind {α β World : Type} (operation : StateM World α)
    (next : α → StateM World β) (before : World) :
    (operation >>= next).run before =
      (let (result, after) := operation.run before
       (next result).run after) := rfl

private theorem acquire_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {active : World → Option FilePath → Prop}
    {created : World → Acquisition} {destination : FilePath}
    (laws : Contracts ops view active created destination) (occupied : ε) (before : World)
    (inScope : active before none) :
    let (result, after) := (acquire ops occupied destination).run.run before
    match result with
    | .error _ => view after destination = view before destination
    | .ok stage => view before destination = none ∧ Separate stage destination ∧
        Ready view active destination stage after := by
  have check := requireAbsent_contract laws occupied none before inScope
  unfold acquire
  rw [run_bind]
  cases hc : (requireAbsent ops occupied destination none).run.run before with
  | mk checked observed =>
    rw [hc] at check
    obtain ⟨observedDest, _, absent, scopedAfter⟩ := check
    cases checked with
    | error _ => exact observedDest
    | ok value =>
      cases value
      dsimp only
      rw [run_mk]
      have allocation := laws.allocate observed scopedAfter (absent rfl)
      cases ha : (ops.allocate destination).run observed with
      | mk allocated opened =>
        rw [ha] at allocation
        obtain ⟨openedDest, fresh⟩ := allocation
        cases allocated with
        | error _ => exact openedDest.trans ((absent rfl).symm.trans observedDest)
        | ok stage =>
          obtain ⟨distinct, _, empty, owns⟩ := fresh stage rfl
          exact ⟨observedDest.symm.trans (absent rfl), distinct, openedDest, ⟨[], empty⟩, owns⟩

/-- The operation contracts suffice for the exact transaction interpreted by the CLIs.
The IO interpretation supplies them under P_lean_runtime and P_output_directory_exclusive. -/
theorem transaction_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {active : World → Option FilePath → Prop}
    {created : World → Acquisition} {destination : FilePath}
    (laws : Contracts ops view active created destination) (occupied invalid : ε) (before : World)
    (inScope : active before none) :
    let (result, after) := (transaction ops occupied invalid destination).run before
    TransactionPost destination (view before) result (view after) := by
  have acquisition := acquire_contract laws occupied before inScope
  unfold transaction
  rw [run_state_bind]
  cases ha : (acquire ops occupied destination).run.run before with
  | mk allocated opened =>
    rw [ha] at acquisition
    cases allocated with
    | error _ => exact ⟨acquisition, trivial⟩
    | ok stage =>
      obtain ⟨absent, distinct, ready⟩ := acquisition
      dsimp only
      rw [run_state_bind]
      have commitResult := commit_contract laws occupied invalid stage opened distinct ready
      cases hr : (commit ops occupied invalid stage destination).run.run opened with
      | mk result committed =>
        rw [hr] at commitResult
        cases result with
        | ok inventory =>
          obtain ⟨actual, valid, published, consumed⟩ := commitResult
          exact ⟨stage, actual, absent, distinct, valid, published, consumed⟩
        | error primary =>
          dsimp only
          rw [run_state_bind]
          have removal := laws.remove stage committed distinct commitResult
          cases hs : (ops.remove stage).run committed with
          | mk removed final =>
            rw [hs] at removal
            obtain ⟨finalDest, _, gone⟩ := removal
            have unchanged := finalDest.trans (commitResult.1.trans absent.symm)
            cases removed with
            | ok value =>
              cases value
              exact ⟨unchanged, distinct, gone rfl⟩
            | error cleanup => exact ⟨unchanged, distinct⟩

end Concrete.Native.Publication
