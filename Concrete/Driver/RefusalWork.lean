import Concrete.Driver.Refusals
import Concrete.FrontEndSize

/-!
# The charged work of a slice 0 front-end refusal (ISS-0124)

`refusal_work`: when the production run of a source refuses in the front end, on either route and at
every profile, `frontEndWork route source` gives the stages that ran, in order, the refusing stage,
the run's exact failure and the charge of each stage up to and including that failure, and their
total is within `refusalBound`:

* `2500000 * size + 500000` when the lexer, the parser, the elaborator or the surface preparation
  refuses;
* `30000000000 * size * (log2 size + 1) + 500000` when the Core checker refuses,

where `size` is the bytes of all the project's files and their number. An empty file costs its own
position table in the parser's coordinate check, so the number of files is part of the bound.
`refusal_work_one_file` is the same for a project of one file, in its bytes.

**The Core checker's bound is not linear** (ISS-0202). Its context (`ConcreteSpec.IndexedContext`) is a
trie over the bits of each local's number, and each of the `n` temporaries of `0 + 0 + ... + 0` is stored
and read there, at `log2` of its number each time. The controls
(`ConcreteChecks/StageInterfaces/RefusalWork.lean`) measure a charge that grows faster than the file at
each size they run. That no linear bound holds is what these measurements and the definitions indicate;
it is not a theorem here.

**What one unit stands for.** In the lexer, the coordinate check and the elaborator, one cell visited
or built, one byte moved, or one test that does not loop (`Concrete.LexWork`, `Concrete.ParserWork`,
`Concrete.ElaborationWork`). In the LL(1) machine, one production entered, right-hand side position
visited or constructor built. In the preparation and the Core checker, the units their own
charges count (`AdmissionInput.prepareWithWork`, `CoreInput.checkStaticWithWork`,
`Admission.checkInputWithWork`). The numerals are not tight.

**The charged code is the code that runs.** The driver's lexer, parser entry and elaborator compile to the
roots `Lex.lexStreamRun`, `ParserWork.parseRun` and `ElaborationWork.elaborateRun` (`Lex.lexStream_eq_run`,
`ParserWork.parse_eq_run`, `ElaborationWork.elaborate_eq_run`, each an equality the compiler applies). Each root
is the `run` of a `BoundedWork` (`Lex.lexStreamBounded`, `ParserWork.parseBounded`,
`ElaborationWork.elaborateBounded`), and `frontEndWork` charges these stages with the same bundles' `work`, whose
`cost_le` fields are what this theorem adds up: the function a root runs is the one whose bound is summed, by
construction. The preparation and Core checker are defined as theirs. There is no second traversal beside the
counted one.

**What is audited and what is read** (`scripts/checks/compiler/ssa_metering.lean`). The preparation and both
Core checkers are roots of its scan of the definitions. For the lexer, the parser entry and the elaborator it
reads the code the compiler builds:
* the driver reaches the three roots and none of the definitions they replace;
* in every function reached from a root, before the compiler optimizes it, a charge carrier flows only
  where the audit allows it. A carrier is a value whose type mentions a charge anywhere: a charge
  (`WorkM α`, or a type built over `WorkM`), a function that takes or gives one after any number of arrows
  (`Unit → WorkM α`), a type applied to one (`List (WorkM α)`), or a type of the project whose definition or
  whose constructors' fields mention one (`Lex.StringSpelling`, `BoundedWork`); a class (`Monad WorkM`) is
  not one. This is the full list of the flows it allows:
  - returned, or passed to a join point;
  - passed to a listed operation at an argument it runs: `bind`'s action and next function, `WorkM.attach`'s
    action, the cast `Eq.ndrec_symm`, `WorkLoop.run`'s step;
  - passed, in an application that supplies every parameter, to a project function at a parameter whose
    declared type is itself a carrier; that function is audited in turn;
  - captured by a closure: a charge it captures must be run by the closure on every path, and the closure
    must itself be run (applied, or passed as `bind`'s next function); what its body does with anything it
    captures is audited like any other code;
  - a bundle: the charged function given to `BoundedWork.mk` as its `work`, in any function (building a
    bundle runs nothing), and the bundle given to `BoundedWork.run`, only in a root.

  A charge must be run in one of these ways on every path. Everything else is refused, each with its own
  diagnostic: a carrier given to a local function (a join point is jumped to, not applied); a carrier in a
  partial application, given as an argument or captured by the local function applied; a carrier given to
  a generic or other non-carrier parameter (`α`, `Unit → α`); to a toolchain function; to an operation that
  is not listed, or at an argument a listed one does not run; to a function value; to a constructor, or held
  as data; a carrier projected or taken apart by a case; a carrier given to code without a definition; a
  closure that does not run a charge it captures on every path; a charge not run on some path; a read of a
  charge's result or cost; and a charge ended outside a root. A variable whose type the audit does not know
  is taken as a carrier, so a case it cannot resolve is refused;
* every `WorkLoop.run` reached is given a step on a list of reviewed steps, by name or in a closure that
  applies it to all its arguments, every other recursive function reached is on a list of reviewed loops,
  and every toolchain function called is constant-time or called from a reviewed site.

Every loop of the lexer, the coordinate check and the elaborator's sum of terms is a step of `WorkLoop.run`,
except the reversal of a built list (`WorkM.reverse`), a reviewed loop whose cost is proved
(`WorkM.reverse_cost`). A `run`
holds the running total itself and adds the charge each step returns: no code receives a loop's total,
so none can drop or shrink it. The sum of terms is a `run` whose step decodes each product with the
decoder's own call (`ElaborationWork.sumTailStep`); the decoder's functions, which call each other on
smaller trees through `bind`, and the sealed parser machine are on the list of reviewed loops. What a step's
code does with a charge it computes, or with any other carrier, is limited to the flows listed above.

**The audit checks the shape of the compiled code; it is not a proof that each charge matches the work it
stands for.** What is not caught (ISS-0205): a step, or a loop on the reviewed list, that charges less than
the work it does; and a charge given to a project function at a parameter whose declared type is a carrier
only through a type computed from another argument (`Sel b`, where `Sel true` is a charge), which the
compiled function no longer sees as a charge. That each step charges what it does, the numerals of its constant-size tests, and that the
listed operations run the carriers they are given, are read from the definitions; none is a theorem or a
check.

**The sealed parser entry.** The sealed registry (`Interfaces.registry`) builds a record whose parser slot holds
the uncharged entry, which checks the coordinates in its own code and walks the entry file once more for its end.
The driver calls `ParserWork.parse` in front of that slot, the same entry by definition, so the slot is built and
never run; the audit checks that nothing in the driver reads it.

**What is outside.** Every stage after the Core checker: lowering, the SSA check and its budget stop
(ISS-0154, ISS-0147), BIR and the emitters. So is the work of a run whose front end accepts, and what the
CLI does around the run: reading the manifest and the files, the source limits (which scan the file once more),
and rendering the diagnostic.
-/

namespace Concrete.Driver.RefusalWork
open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.Core.SourcePathSpan (File Project.files)
open Concrete.Interfaces Concrete.Driver.Refusals
open Concrete.ParserWork Concrete.ElaborationWork Concrete.FrontEndSize
open Concrete.Lex (entryBytes work_bind_result work_bind_cost work_pure_result work_pure_cost)

/-- The stages of the front end, in the order they run. -/
inductive FrontStage where
  | lexer | parser | elaborator | preparation | coreChecker
  deriving DecidableEq, Repr

/-- The stages that run before this one. -/
def FrontStage.earlier : FrontStage → List FrontStage
  | .lexer => []
  | .parser => [.lexer]
  | .elaborator => [.lexer, .parser]
  | .preparation => [.lexer, .parser, .elaborator]
  | .coreChecker => [.lexer, .parser, .elaborator, .preparation]

/-- A refusal of the front end: the stages that passed, each with its charge, the stage that refused, its
charge up to the refusal, and the failure the run reports. -/
structure FrontRefusal where
  passed : List (FrontStage × Nat)
  stage : FrontStage
  units : Nat
  failure : Failure

def FrontRefusal.total (refusal : FrontRefusal) : Nat := (refusal.passed.map Prod.snd).sum + refusal.units

/-- Surface preparation as the route's stage runs it: one slice test and the sealed preparation. -/
def preparationWork (pending : AdmissionInput (sliceLanguage slice0)) :
    WorkM (Except RefusalCause (CoreInput (sliceLanguage slice0))) := do
  WorkM.charge 1
  pending.prepareWithWork

/-- The Core checker as the route's stage runs it. -/
def coreWork (route : Route) (core : CoreInput (sliceLanguage slice0)) : WorkM (Option AdmissionFailure) := do
  WorkM.charge 1
  match route with
  | .checked => match ← Admission.checkInputWithWork core with
    | .error failure => return some failure
    | .ok _ => return none
  | .unchecked => match ← core.checkStaticWithWork with
    | .error failure => return some failure
    | .ok _ => return none

/-- The route's form of a failure of the preparation or the Core checker. -/
def routeFailure : Route → AdmissionFailure → Failure
  | .checked, failure => .admission failure
  | .unchecked, failure => .stage (.admission failure)

/-- The front end of the production run with the charge of each stage: its refusal, or nothing when
it accepts. It takes no profile: no stage before lowering reads one. The lexer, the parser and the
elaborator are the charged functions of the bundles whose `run` the compiled roots are
(`Lex.lexStreamBounded`, `ParserWork.parseBounded`, `ElaborationWork.elaborateBounded`). -/
def frontEndWork (route : Route) (source : Source) : Option FrontRefusal :=
  let lexed := Lex.lexStreamBounded.work source
  match lexed.result with
  | .error refusal => some ⟨[], .lexer, lexed.cost, .lex refusal⟩
  | .ok stream =>
    let parsed := (parseBounded slice0).work stream
    match parsed.result with
    | .error refusal => some ⟨[(.lexer, lexed.cost)], .parser, parsed.cost, .parse refusal⟩
    | .ok ast =>
      let elaborated := elaborateBounded.work ast
      match elaborated.result with
      | .error refusal => some ⟨[(.lexer, lexed.cost), (.parser, parsed.cost)], .elaborator, elaborated.cost,
          .elaborate refusal⟩
      | .ok pending =>
        let prepared := preparationWork pending
        match prepared.result with
        | .error cause => some ⟨[(.lexer, lexed.cost), (.parser, parsed.cost), (.elaborator, elaborated.cost)],
            .preparation, prepared.cost, routeFailure route (.refused cause)⟩
        | .ok core =>
          let checked := coreWork route core
          checked.result.map fun failure =>
            ⟨[(.lexer, lexed.cost), (.parser, parsed.cost), (.elaborator, elaborated.cost),
              (.preparation, prepared.cost)], .coreChecker, checked.cost, routeFailure route failure⟩

/-- The bytes of the project's files and their number. -/
def projectSize (source : Source) : Nat := projectBytes source + source.project.files.length

/-- The bound on the total charge, by the stage that refuses. -/
def refusalBound (stage : FrontStage) (size : Nat) : Nat :=
  match stage with
  | .coreChecker => 30000000000 * (size * (size.log2 + 1)) + 500000
  | _ => 2500000 * size + 500000

/-! ## The charged front end is the production run's -/

/-- The failure a result reports. -/
private def failureOf {α : Type} : Except Failure α → Option Failure
  | .error failure => some failure
  | .ok _ => none

/-- The production front end of a route, its accepted value forgotten. -/
private def routeFront (profile : Profile) : Route → Source → Option Failure
  | .checked, source => failureOf (front (production profile) source)
  | .unchecked, source => failureOf (uncheckedCore (production profile) source)

private theorem coreWork_checked (profile : Profile) (core : CoreInput (sliceLanguage slice0)) :
    (coreWork .checked core).result.map (routeFailure .checked) =
      failureOf (((production profile).checkCore core).mapError Failure.admission) := by
  have checks : (production profile).checkCore core = (Admission.checkInputWithWork core).result := rfl
  rw [checks]
  simp only [coreWork, work_bind_result]
  cases (Admission.checkInputWithWork core).result <;> rfl

private theorem coreWork_unchecked (core : CoreInput (sliceLanguage slice0)) :
    (coreWork .unchecked core).result.map (routeFailure .unchecked) =
      failureOf (core.checkStatic.mapError fun failure => Failure.stage (.admission failure)) := by
  have checks : core.checkStatic = core.checkStaticWithWork.result := rfl
  rw [checks]
  simp only [coreWork, work_bind_result]
  cases core.checkStaticWithWork.result <;> rfl

/-- The charged front end refuses exactly when the production front end does, with its failure. -/
private theorem frontEndWork_failure (profile : Profile) (route : Route) (source : Source) :
    (frontEndWork route source).map FrontRefusal.failure = routeFront profile route source := by
  have sides : routeFront profile route source =
      match (Lex.lexStream source) with
      | .error refusal => some (.lex refusal)
      | .ok stream =>
        match parse slice0 stream with
        | .error refusal => some (.parse refusal)
        | .ok ast =>
          match IntegratedCore.elaborate slice0 ast with
          | .error refusal => some (.elaborate refusal)
          | .ok pending =>
            match route with
            | .checked => failureOf (((registry (production profile)).admission.run pending).mapError .admission)
            | .unchecked => failureOf (do
              let prepared ← ((registry (production profile)).eligibility.run pending).mapError .stage
              ((registry (production profile)).typing.run prepared).mapError .stage) := by
    cases route <;>
    · simp only [routeFront, front, uncheckedCore]
      change failureOf ((Lex.lexStream source).mapError Failure.lex >>= _) = _
      cases Lex.lexStream source with
      | error => rfl
      | ok stream =>
        dsimp only
        change failureOf ((parse slice0 stream).mapError Failure.parse >>= _) = _
        cases parse slice0 stream with
        | error => rfl
        | ok ast =>
          dsimp only
          change failureOf ((IntegratedCore.elaborate slice0 ast).mapError Failure.elaborate >>= _) = _
          cases IntegratedCore.elaborate slice0 ast <;> rfl
  rw [sides]
  -- The bundle computes `ElaborationWork.elaborate`, which is the registered elaborator by definition.
  have elaborates (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
      (elaborateBounded.work ast).result = IntegratedCore.elaborate slice0 ast :=
    elaborateBounded.result_eq ast
  simp only [frontEndWork, Lex.lexStreamBounded.result_eq, (parseBounded slice0).result_eq, elaborates]
  split
  · rfl
  · split
    · rfl
    · split
      · rfl
      · rename_i pending elaborated
        obtain ⟨program, same, _⟩ := elaborate_size elaborated
        have here : pending.slice = slice0 := same ▸ rfl
        have prepares : (preparationWork pending).result = pending.prepare := rfl
        rw [prepares]
        cases route with
        | checked =>
          change _ = failureOf (Except.mapError Failure.admission (if pending.slice = slice0 then _ else _))
          rw [ite_eq_left here]
          cases prepared : pending.prepare with
          | error => rfl
          | ok core =>
            dsimp only
            rw [Option.map_map]
            refine (coreWork_checked profile core).trans ?_
            change _ = failureOf (Except.mapError Failure.admission
              (((production profile).checkCore core).map fun discharges =>
                (⟨core, discharges⟩ : Admitted (sliceLanguage slice0))))
            cases (production profile).checkCore core <;> rfl
        | unchecked =>
          change _ = failureOf (Except.mapError Failure.stage (if pending.slice = slice0 then _ else _) >>= _)
          rw [ite_eq_left here]
          change _ = failureOf (Except.mapError Failure.stage ((pending.prepare).mapError fun cause =>
            StageFailure.admission (.refused cause)) >>= _)
          cases prepared : pending.prepare with
          | error => rfl
          | ok core =>
            have core0 : core.slice = slice0 := (pending.preparedSlice prepared).trans here
            change _ = failureOf (Except.mapError Failure.stage (if core.slice = slice0 then _ else _))
            rw [ite_eq_left core0]
            dsimp only
            rw [Option.map_map]
            refine (coreWork_unchecked core).trans ?_
            cases core.checkStatic <;> rfl

/-! ## The bound -/

/-- The stages a charged refusal lists are the ones that run before the stage that refused. -/
theorem frontEndWork_stages {route : Route} {source : Source} {refusal : FrontRefusal}
    (ran : frontEndWork route source = some refusal) : refusal.passed.map Prod.fst = refusal.stage.earlier := by
  unfold frontEndWork at ran
  dsimp only at ran
  repeat' split at ran
  all_goals first
    | (cases ran; rfl)
    | (obtain ⟨_, _, rfl⟩ := Option.map_eq_some_iff.mp ran; rfl)

private theorem preparationWork_cost (pending : AdmissionInput (sliceLanguage slice0)) :
    (preparationWork pending).cost ≤ 18000 * pending.preparationWorkSize + 1 := by
  have cost := pending.prepareWithWork_bound
  simp only [preparationWork, work_bind_cost, WorkM.charge_cost]
  omega

private theorem coreWork_cost (route : Route) (core : CoreInput (sliceLanguage slice0)) :
    (coreWork route core).cost ≤ 106363 * core.admissionWorkSize + 654 := by
  have checked := Admission.checkInputWithWork_bound core
  have typed := core.checkStaticWithWork_bound
  rw [Admission.checkedEntryBudget_closed] at checked
  rw [staticEntryBudget_closed] at typed
  simp only [coreWork, work_bind_cost, WorkM.charge_cost]
  cases route <;> simp only [work_bind_cost] <;> split <;> simp only [work_pure_cost] <;> omega

/-- The Core side's size bound in the size of the project. -/
private theorem core_size {program size : Nat} (small : program ≤ 5 * size) (some' : 1 ≤ size) :
    66 + (1200 * program + 4) * (3 * ((1200 * program + 3).log2 + 1) + 2) + program ≤
      264247 * (size * (size.log2 + 1)) := by
  have wide : (1200 * program + 3).log2 ≤ size.log2 + 13 := by
    have below : size < 2 ^ (size.log2 + 1) := Nat.lt_log2_self
    have whole : 1200 * program + 3 < 2 ^ (size.log2 + 14) := by
      rw [show size.log2 + 14 = (size.log2 + 1) + 13 by omega, Nat.pow_add]
      have : (2 : Nat) ^ 13 = 8192 := by decide
      omega
    exact Nat.le_of_lt_succ ((Nat.log2_lt (by omega)).mpr whole)
  have product : (1200 * program + 4) * (3 * ((1200 * program + 3).log2 + 1) + 2) ≤
      (6004 * size) * (44 * (size.log2 + 1)) := Nat.mul_le_mul (by omega) (by omega)
  have order : (6004 * size) * (44 * (size.log2 + 1)) = 264176 * (size * (size.log2 + 1)) := by
    rw [Nat.mul_assoc, Nat.mul_left_comm size 44, ← Nat.mul_assoc]
  have least : size ≤ size * (size.log2 + 1) := Nat.le_mul_of_pos_right _ (Nat.succ_pos _)
  omega

/-- A source the lexer accepts has a file. -/
private theorem lexed_files {source : Source} {stream : TokenStream} (lexed : Lex.lexStream source = .ok stream) :
    1 ≤ source.project.files.length := by
  unfold Lex.lexStream at lexed
  split at lexed
  · cases lexed
  · rename_i file found
    obtain ⟨inside, _⟩ := Array.getElem?_eq_some_iff.mp found
    simp only [Project.files, Array.length_toList]
    omega

/-- The total of a charged refusal is within the bound of its stage. -/
theorem frontEndWork_total {route : Route} {source : Source} {refusal : FrontRefusal}
    (ran : frontEndWork route source = some refusal) :
    refusal.total ≤ refusalBound refusal.stage (projectSize source) := by
  have lexCost : _ ≤ 658 * entryBytes source + 1 := Lex.lexStreamBounded.cost_le source
  have entry := entryBytes_le source
  unfold frontEndWork at ran
  dsimp only at ran
  simp only [Lex.lexStreamBounded.result_eq, (parseBounded slice0).result_eq, elaborateBounded.result_eq] at ran
  split at ran
  · cases ran
    simp only [FrontRefusal.total, refusalBound, projectSize, List.map_nil, List.sum_nil]
    omega
  · rename_i stream lexed
    have origin := Parse.lexStream_source_eq lexed
    have tokens := lexed_size lexed
    have view := parserView_size stream
    have parseCost : _ ≤ 2 * projectBytes stream.source + 3 * stream.source.project.files.length +
        27600 * stream.tokens.size + 27591 := (parseBounded slice0).cost_le stream
    rw [origin] at parseCost
    split at ran
    · cases ran
      simp only [FrontRefusal.total, refusalBound, projectSize, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]
      omega
    · rename_i ast parsed
      have weight := parsed_weight parsed
      have steps := sliceParser_steps_le slice0 stream.parserView
      have count : stream.parserView.tokens.size = stream.tokens.size := by simp [TokenStream.parserView]
      rw [stepsPerToken_eq, count] at steps
      have elabCost : _ ≤ 16 * astWeight ast + 3 := elaborateBounded.cost_le ast
      split at ran
      · cases ran
        simp only [FrontRefusal.total, refusalBound, projectSize, List.map_cons, List.map_nil, List.sum_cons,
          List.sum_nil]
        omega
      · rename_i pending elaborated
        obtain ⟨program, same, size⟩ := parsed_program_size parsed elaborated
        have prepCost := preparationWork_cost pending
        have prepSize := preparation_size ast.source.project program
        rw [← same] at prepSize
        split at ran
        · cases ran
          simp only [FrontRefusal.total, refusalBound, projectSize, List.map_cons, List.map_nil, List.sum_cons,
            List.sum_nil]
          omega
        · rename_i core prepared
          obtain ⟨failure, _, rfl⟩ := Option.map_eq_some_iff.mp ran
          have checkCost := coreWork_cost route core
          have coreSize : core.admissionWorkSize ≤ _ := prepared_core_size (same ▸ prepared)
          have files := Nat.le_trans (lexed_files lexed) (Nat.le_add_left _ (projectBytes source))
          have bound := core_size (program := bodySize program.body) (size := projectSize source)
            (by unfold projectSize; omega) files
          have least : projectSize source ≤ projectSize source * ((projectSize source).log2 + 1) :=
            Nat.le_mul_of_pos_right _ (Nat.succ_pos _)
          simp only [FrontRefusal.total, refusalBound, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]
          unfold projectSize at *
          omega

/-! ## The theorem -/

/-- A run whose front end does not accept reports the front end's failure. -/
private theorem run_front {profile : Profile} {route : Route} {source : Source} {failure : Failure}
    (ran : run (production profile) route source = .error failure) (early : ¬ FrontAccepts profile route source) :
    routeFront profile route source = some failure := by
  cases route with
  | checked =>
    rw [run_checked] at ran
    simp only [routeFront]
    cases accepted : front (production profile) source with
    | ok admitted => exact (early ⟨admitted, accepted⟩).elim
    | error => rw [accepted] at ran; cases ran; rfl
  | unchecked =>
    simp only [routeFront]
    cases accepted : uncheckedCore (production profile) source with
    | ok core => exact (early ⟨core, accepted⟩).elim
    | error reported =>
      unfold uncheckedCore at accepted
      unfold run afterParse at ran
      revert ran accepted
      cases (registry (production profile)).lexer.run source with
      | error => intro ran accepted; cases ran; cases accepted; rfl
      | ok stream =>
        change (_ >>= _) = _ → (_ >>= _) = _ → _
        dsimp only [Except.mapError, bind, Except.bind]
        cases parse slice0 stream with
        | error => intro ran accepted; cases ran; cases accepted; rfl
        | ok ast =>
          dsimp only
          cases (registry (production profile)).elaborator.run ast with
          | error => intro ran accepted; cases ran; cases accepted; rfl
          | ok pending =>
            dsimp only
            cases (registry (production profile)).eligibility.run pending with
            | error => intro ran accepted; cases ran; cases accepted; rfl
            | ok prepared =>
              dsimp only
              cases (registry (production profile)).typing.run prepared with
              | error => intro ran accepted; cases ran; cases accepted; rfl
              | ok => intro _ accepted; cases accepted

/-- **The charged work of a front-end refusal (ISS-0124, slice 0).** Whenever the production run of a source,
at any profile and on either route, refuses in the front end, `frontEndWork` gives that refusal: the
failure the run reports, the stages that ran before it, each with its charge, and the refusing stage
with its charge up to the failure. The total is within `refusalBound`: linear in the project's bytes and
number of files, with a logarithm more when the Core checker refuses. -/
theorem refusal_work {profile : Profile} {route : Route} {source : Source} {failure : Failure}
    (ran : run (production profile) route source = .error failure) (early : ¬ FrontAccepts profile route source) :
    ∃ refusal, frontEndWork route source = some refusal ∧ refusal.failure = failure ∧
      refusal.passed.map Prod.fst = refusal.stage.earlier ∧
      refusal.total ≤ refusalBound refusal.stage (projectBytes source + source.project.files.length) := by
  have same := (frontEndWork_failure profile route source).trans (run_front ran early)
  obtain ⟨refusal, charged, failed⟩ := Option.map_eq_some_iff.mp same
  exact ⟨refusal, charged, failed, frontEndWork_stages charged, frontEndWork_total charged⟩

/-- `refusal_work` for a project of one file, in that file's bytes. -/
theorem refusal_work_one_file {profile : Profile} {route : Route} {source : Source} {failure : Failure} {file : File}
    (one : source.project.files = [file])
    (ran : run (production profile) route source = .error failure) (early : ¬ FrontAccepts profile route source) :
    ∃ refusal, frontEndWork route source = some refusal ∧ refusal.failure = failure ∧
      refusal.passed.map Prod.fst = refusal.stage.earlier ∧
      refusal.total ≤ refusalBound refusal.stage (file.source.bytes.length + 1) := by
  have size : projectBytes source + source.project.files.length = file.source.bytes.length + 1 := by
    simp [projectBytes, one]
  exact size ▸ refusal_work ran early

end Concrete.Driver.RefusalWork
