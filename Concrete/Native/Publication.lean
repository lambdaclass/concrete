import Concrete.PremiseCatalog

open System

namespace Concrete.Native.Publication

/-- A directory listing obtained without following the listed entries' symlinks. -/
structure Entry where
  name : String
  regular : Bool
  deriving DecidableEq

abbrev Inventory := List String

def validate (expected : Inventory) (actual : List Entry) : Bool :=
  actual.all (·.regular) && expected.mergeSort == (actual.map (·.name)).mergeSort

theorem validate_inventory {expected : Inventory} {actual : List Entry}
    (valid : validate expected actual = true) :
    (∀ entry ∈ actual, entry.regular = true) ∧ (actual.map (·.name)).Perm expected := by
  simp only [validate, Bool.and_eq_true, List.all_eq_true, beq_iff_eq] at valid
  exact ⟨valid.1, (List.mergeSort_perm _ _).symm.trans
    (valid.2 ▸ List.mergeSort_perm _ _)⟩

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

/-- The shared publication transaction. `P_output_directory_exclusive` applies from its
first absence check through its last operation. -/
def transaction {m : Type → Type} [Monad m] {ε : Type}
    (ops : Ops m ε) (occupied invalid : ε) (destination : FilePath) : m (Outcome ε) := do
  match ← (requireAbsent ops occupied destination none).run with
  | .error primary => return .refused primary
  | .ok () =>
    match ← ops.allocate destination with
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

/-- The operation contracts constrain the filesystem view of an arbitrary execution state.
They frame the resolved destination and the owned stage, and leave other paths and execution
state unrestricted. Failed removal may leave any remainder of the stage. -/
structure Contracts {ε World : Type} (ops : Ops (StateM World) ε) (view : World → Filesystem)
    (destination : FilePath) : Prop where
  occupied : ∀ stage before,
    let (result, after) := (ops.occupied destination stage).run before
    view after destination = view before destination ∧
      (∀ owned ∈ stage, view after owned = view before owned) ∧ (∀ present, result = .ok present → (present = true ↔ view before destination ≠ none))
  allocate : ∀ before,
    let (result, after) := (ops.allocate destination).run before
    view after destination = view before destination ∧
      (∀ stage, result = .ok stage →
        stage ≠ destination ∧ view after stage = some (.directory []))
  prepare : ∀ stage before,
    view ((ops.prepare stage).run before).2 destination = view before destination
  write : ∀ stage records before,
    view ((ops.write stage records).run before).2 destination = view before destination
  inspect : ∀ stage before,
    let (result, after) := (ops.inspect stage).run before
    view after destination = view before destination ∧
      (∀ actual, result = .ok actual →
        ∃ children, actual = entries children ∧ view after stage = some (.directory children))
  flush : ∀ stage before,
    view ((ops.flush stage).run before).2 destination = view before destination ∧
    view ((ops.flush stage).run before).2 stage = view before stage
  rename : ∀ stage before, view before destination = none →
    let (result, after) := (ops.rename stage destination).run before
    match result with
    | .ok () => view after destination = view before stage ∧ view after stage = none
    | .error _ => view after destination = view before destination
  remove : ∀ stage before, stage ≠ destination →
    let (result, after) := (ops.remove stage).run before
    view after destination = view before destination ∧ (result = .ok () → view after stage = none)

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
    {view : World → Filesystem}
    {destination : FilePath} (laws : Contracts ops view destination) (occupied : ε)
    (stage : Option FilePath) (before : World) :
    let (result, after) := (requireAbsent ops occupied destination stage).run.run before
    view after destination = view before destination ∧ (∀ owned ∈ stage, view after owned = view before owned) ∧
      (result = .ok () → view after destination = none) := by
  have effect := laws.occupied stage before
  unfold requireAbsent
  rw [run_bind, run_mk]
  cases h : (ops.occupied destination stage).run before with
  | mk result after =>
    rw [h] at effect
    obtain ⟨dest, owned, present⟩ := effect
    cases result with
    | error e => exact ⟨dest, owned, fun impossible => nomatch impossible⟩
    | ok value =>
      cases value with
      | false => exact ⟨dest, owned, fun _ => dest.trans (by simpa using present)⟩
      | true => exact ⟨dest, owned, fun impossible => nomatch impossible⟩

private theorem publishNew_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem}
    {destination : FilePath} (laws : Contracts ops view destination) (occupied : ε)
    (stage : FilePath) (before : World) :
    let (result, after) := (publishNew ops occupied stage destination).run.run before
    match result with
    | .ok () => view after destination = view before stage ∧ view after stage = none
    | .error _ => view after destination = view before destination := by
  have check := requireAbsent_contract laws occupied (some stage) before
  unfold publishNew
  rw [run_bind]
  cases h : (requireAbsent ops occupied destination (some stage)).run.run before with
  | mk result after =>
    rw [h] at check
    obtain ⟨dest, owned, absent⟩ := check
    cases result with
    | error _ => exact dest
    | ok value =>
      cases value
      have renamed := laws.rename stage after (absent rfl)
      dsimp only
      rw [run_mk]
      cases hr : (ops.rename stage destination).run after with
      | mk outcome final =>
        rw [hr] at renamed
        cases outcome with
        | error _ => exact renamed.trans dest
        | ok value =>
          cases value
          exact ⟨renamed.1.trans (owned stage (by simp)), renamed.2⟩

private theorem prepareStage_frame {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem} {destination : FilePath} (laws : Contracts ops view destination)
    (stage : FilePath) (before : World) :
    view ((prepareStage ops stage).run.run before).2 destination = view before destination := by
  have prepared := laws.prepare stage before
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
      have written := laws.write stage pending.records built
      cases hw : (ops.write stage pending.records).run built with
      | mk result recorded =>
        rw [hw] at written
        cases result <;> exact written.trans prepared

/-- On success the inventory is the producer's inventory up to permutation, all entries
are regular, the exact inspected directory is at the destination, and the stage is gone.
On failure the destination is unchanged. -/
def CommitPost {ε : Type} (destination stage : FilePath) (before : Filesystem)
    (result : Except ε Inventory) (after : Filesystem) : Prop :=
  match result with
  | .ok inventory => ∃ children, validate inventory (entries children) = true ∧
      after destination = some (.directory children) ∧ after stage = none
  | .error _ => after destination = before destination

theorem commit_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem}
    {destination : FilePath} (laws : Contracts ops view destination) (occupied invalid : ε)
    (stage : FilePath) (before : World) :
    let (result, after) := (commit ops occupied invalid stage destination).run.run before
    CommitPost destination stage (view before) result (view after) := by
  have prep := prepareStage_frame laws stage before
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
      have inspection := laws.inspect stage built
      cases hi : (ops.inspect stage).run built with
      | mk inspected listed =>
        rw [hi] at inspection
        obtain ⟨inspectedDest, inventory⟩ := inspection
        cases inspected with
        | error e => exact inspectedDest.trans prep
        | ok actual =>
          dsimp only
          cases valid : validate expected actual with
          | false => exact inspectedDest.trans prep
          | true =>
            simp only [ite_true]
            rw [run_bind, run_mk]
            have flushed := laws.flush stage listed
            cases hf : (ops.flush stage).run listed with
            | mk result next =>
              rw [hf] at flushed
              obtain ⟨flushedDest, flushedStage⟩ := flushed
              have untouched := flushedDest.trans (inspectedDest.trans prep)
              cases result with
              | error e => exact untouched
              | ok _ =>
                dsimp only
                rw [run_bind]
                have published := publishNew_contract laws occupied stage next
                cases hr : (publishNew ops occupied stage destination).run.run next with
                | mk result final =>
                  rw [hr] at published
                  cases result with
                  | error e => exact published.trans untouched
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
    ∃ stage children, before destination = none ∧ stage ≠ destination ∧
      validate inventory (entries children) = true ∧ after destination = some (.directory children) ∧
      after stage = none
  | .refused _ cleanup =>
    after destination = before destination ∧
      match cleanup with
      | .unallocated => True
      | .removed stage => stage ≠ destination ∧ after stage = none
      | .failed stage _ => stage ≠ destination

private theorem run_state_bind {α β World : Type} (operation : StateM World α)
    (next : α → StateM World β) (before : World) :
    (operation >>= next).run before =
      (let (result, after) := operation.run before
       (next result).run after) := rfl

/-- The operation contracts suffice for the exact transaction interpreted by the CLIs.
The IO interpretation uses `P_lean_runtime` and `P_output_directory_exclusive`. -/
theorem transaction_contract {ε World : Type} {ops : Ops (StateM World) ε}
    {view : World → Filesystem}
    {destination : FilePath} (laws : Contracts ops view destination)
    (occupied invalid : ε) (before : World) :
    let (result, after) := (transaction ops occupied invalid destination).run before
    TransactionPost destination (view before) result (view after) := by
  have check := requireAbsent_contract laws occupied none before
  unfold transaction
  rw [run_state_bind]
  cases hc : (requireAbsent ops occupied destination none).run.run before with
  | mk checked observed =>
    rw [hc] at check
    obtain ⟨observedDest, _, absent⟩ := check
    cases checked with
    | error primary => exact ⟨observedDest, trivial⟩
    | ok value =>
      cases value
      dsimp only
      rw [run_state_bind]
      have allocation := laws.allocate observed
      cases ha : (ops.allocate destination).run observed with
      | mk allocated opened =>
        rw [ha] at allocation
        obtain ⟨openedDest, fresh⟩ := allocation
        cases allocated with
        | error primary => exact ⟨openedDest.trans observedDest, trivial⟩
        | ok stage =>
          obtain ⟨distinct, _⟩ := fresh stage rfl
          dsimp only
          rw [run_state_bind]
          have commitResult := commit_contract laws occupied invalid stage opened
          cases hr : (commit ops occupied invalid stage destination).run.run opened with
          | mk result committed =>
            rw [hr] at commitResult
            cases result with
            | ok inventory =>
              obtain ⟨actual, valid, published, consumed⟩ := commitResult
              exact ⟨stage, actual, observedDest.symm.trans (absent rfl), distinct, valid, published, consumed⟩
            | error primary =>
              dsimp only
              rw [run_state_bind]
              have removal := laws.remove stage committed distinct
              cases hs : (ops.remove stage).run committed with
              | mk removed final =>
                rw [hs] at removal
                obtain ⟨finalDest, gone⟩ := removal
                have unchanged := finalDest.trans (commitResult.trans (openedDest.trans observedDest))
                cases removed with
                | ok value =>
                  cases value
                  exact ⟨unchanged, distinct, gone rfl⟩
                | error cleanup => exact ⟨unchanged, distinct⟩

end Concrete.Native.Publication
