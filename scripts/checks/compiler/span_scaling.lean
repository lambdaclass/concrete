import Concrete.Driver.Registry
import ConcreteSpecEvidence.Ident
import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Concrete.CheckAnswer

open ConcreteSpec.Core SourcePathSpan

private def loadProject (bytes : List UInt8) : Project :=
  Project.singleton mainSourcePath (.ofBytes bytes)

private def editedProject := loadProject [97, 9, 99]

-- The former public constructor accepted this payload under the edited project.
/--
error: Invalid `⟨...⟩` notation: Constructor for `ConcreteSpec.Core.SourcePathSpan.ScopedSpan` is marked as private
-/
#guard_msgs in
example : ScopedSpan editedProject := ⟨scopedTabSpan.toSpan⟩

-- The constructor tactic can still be used for valid issuance, but must
-- establish the originating file's location rules as well as its presence.
example : ScopedSpan editedProject := by
  constructor
  case toSpan => exact scopedTabSpan.toSpan
  case issued =>
    fail_if_success
      exact (show scopedTabSpan.fileId.index < editedProject.entries.size from by decide)
    fail_if_success decide
    exact ⟨File.load mainSourcePath (.ofBytes [97, 9, 99]), by decide, rfl⟩

-- The former normative module exported an unrestricted past-end issuer.
example : True := by
  fail_if_success
    exact (fun (_ : (project : Project) → SourcePath → Nat → Nat → Option (ScopedSpan project)) =>
      True.intro) Controls.projectPastEnd
  trivial

example : bindSource tabProject editedProject scopedTabSpan = none := by decide

example (span : ScopedSpan tabProject)
    (raw : span.toSpan = Controls.pastEnd) : False := by
  have issued := span.issued
  rw [raw] at issued
  obtain ⟨file, valid, found⟩ := issued
  have fileEq : file = File.load mainSourcePath tabSource := Option.some.inj found.symm
  subst file
  exact (by decide : ¬ Controls.pastEnd.LocationOk tabSource) valid

example :
    let file := File.load mainSourcePath tabSource
    file.matchesLocation Controls.pastEnd = false ∧
      file.matchesLocation Controls.wrongLine = false ∧
      file.matchesLocation Controls.wrongColumn = false := by decide

open Lean in
run_cmd do
  for theoremName in [``Controls.bindPastEnd_violates_correct,
      ``Controls.bindIgnoringLine_violates_correct, ``Controls.bindIgnoringColumn_violates_correct,
      ``Project.findId_eq, ``projectSpan_correct, ``projectSpan_progress, ``projectSpan_safety,
      ``bindSource_correct] do
    if (← Lean.collectAxioms theoremName).contains ``Classical.choice then
      logError m!"{theoremName} depends on Classical.choice"

private def fixturePath (name : String) : Concrete.CheckAnswer.Check SourcePath :=
  match SourcePath.parse (.ofBytes name.toUTF8.data.toList) with
  | .ok path => pure path
  | .error _ => Concrete.CheckAnswer.fail (s!"invalid fixture path {name}")

private def pathFor (index : Nat) : Concrete.CheckAnswer.Check SourcePath :=
  fixturePath s!"file{index}.con"

private def loadFiles (count : Nat) (source : SourceText) (last : List SourcePath := []) : Concrete.CheckAnswer.Check Project := do
  let files ← (List.range count).mapM pathFor
  let paths := files ++ last
  match checked : SourcePath.Project.check paths with
  | .error error => Concrete.CheckAnswer.fail (s!"fixture project failed admission: {repr error}")
  | .ok () => return Project.load (paths.map (File.load · source)).toArray (by
      simpa [List.map_map, Function.comp_def, File.load] using
        SourcePath.Project.check_safety paths checked)

private def checkLexer : Concrete.CheckAnswer.Check Unit := do
  let src := "a\r\nb\rc\nd".toUTF8
  let fileId : FileId := ⟨3⟩
  let .ok tokens := Concrete.Lex.lex src fileId
    | Concrete.CheckAnswer.fail ("lexer refused the line-ending control")
  let observed := tokens.map fun t => (t.span.start, t.span.stop, t.span.line, t.span.column)
  unless observed == [(0, 1, 1, 1), (3, 4, 2, 1), (5, 6, 3, 1), (7, 8, 4, 1)] &&
      tokens.all (fun t => decide (t.span.fileId = fileId)) do
    Concrete.CheckAnswer.fail (s!"lexer reported unexpected spans: {repr tokens}")

private abbrev lcbProfile : Concrete.Interfaces.Profile :=
  Concrete.Driver.productionProfile .lcb .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes

/-- The trap table of the unchecked run of `concrete build`'s pipeline on `input`, which keeps
every addition origin. -/
private def registeredSites (input : Concrete.Stages.Input) :
    Except Concrete.Refusal Concrete.Interfaces.TrapTable :=
  ((Concrete.Driver.run (Concrete.Driver.production lcbProfile) .unchecked input.stageSource).map
    (fun (output : Concrete.Interfaces.LCBInput lcbProfile) => output.sites)).mapError
    (Concrete.Driver.Failure.toRefusal .lcb)

/-- The site's lexical origin, projected into `project` with its recorded coordinates. -/
private def originSpan (project : Project) (origin : ConcreteSpec.StageInterface.FileSpan) :
    Option (ScopedSpan project) := do
  let projected ← projectSpanAt project origin.file origin.startOffset origin.endOffset
  if projected.line = origin.line ∧ projected.col = origin.col then some projected else none

/-- The BIR carrier of the checked run of `concrete build`'s pipeline on `input`: the run's
own stage output (`Driver.afterAdmissionCarriers`, whose final output is the run's,
`Driver.afterAdmissionCarriers_output`). BIR keeps its project. -/
private def registeredBIR (input : Concrete.Stages.Input) :
    Except Concrete.Refusal
      (Concrete.Interfaces.BIR (Concrete.Interfaces.sliceLoweringLanguage
        ConcreteSpec.StageInterface.slice0) lcbProfile) :=
  (((Concrete.Driver.front (Concrete.Driver.production lcbProfile) input.stageSource).bind
    (Concrete.Driver.afterAdmissionCarriers (Concrete.Driver.production lcbProfile))).map
      (·.bir)).mapError (Concrete.Driver.Failure.toRefusal .lcb)

/-- The project-substitution control at the registered carrier: the BIR the run produces
binds its operator origin to the source's bytes through its own project, and rebuilding it
with `replacement`'s project and the original payload loses that binding. -/
private def checkCarrierProject (input : Concrete.Stages.Input) (replacement : Project)
    (op : ConcreteSpec.StageInterface.FileSpan) : Concrete.CheckAnswer.Check Unit := do
  let .ok bir := registeredBIR input
    | Concrete.CheckAnswer.fail ("the checked run refused the source")
  unless bir.origins.any (·.lexical == op) do
    Concrete.CheckAnswer.fail ("the BIR carrier lost the operator origin")
  let some span := originSpan bir.project op
    | Concrete.CheckAnswer.fail ("the BIR carrier's project does not issue the operator span")
  unless (bindSource bir.project input.project span).isSome &&
      (bindSource bir.project replacement span).isNone do
    Concrete.CheckAnswer.fail ("the BIR carrier's project is not the source project")
  let swapped : Concrete.Interfaces.BIR _ lcbProfile := { bir with project := replacement }
  let some reissued := originSpan swapped.project op
    | Concrete.CheckAnswer.fail ("the edited project does not issue the operator range")
  unless (bindSource swapped.project input.project reissued).isNone do
    Concrete.CheckAnswer.fail ("a carrier rebuilt under an edited project still binds to the source")

/-- The `+` leaves of a registered parse tree, in order. -/
private partial def plusLeaves : ConcreteSpec.StageInterface.SyntaxTree →
    List ConcreteSpec.StageInterface.FileSpan
  | .leaf token => if token.value.kind == .plus then [token.span] else []
  | .node _ fields => fields.flatMap plusLeaves

/-- The per-stage correspondence of one addition's span on the registered front end
(`Driver.front` of `concrete build`'s pipeline: its lexer, parser, elaborator and admission
stages, run one at a time): the lexer's `+` token span, the parse tree's `+` leaf, the
elaborated return statement's operator span, and the admitted Core operation's lexical origin
are one span, and the return statement's span names `fileId`. Returns that span. -/
private def checkFrontSpans (input : Concrete.Stages.Input) (fileId : FileId) (index : Nat) :
    Concrete.CheckAnswer.Check ConcreteSpec.StageInterface.FileSpan := do
  let r := Concrete.Interfaces.registry (Concrete.Driver.production lcbProfile)
  let .ok stream := r.lexer.run input.stageSource
    | Concrete.CheckAnswer.fail (s!"registered lexer refused file {index}")
  let [token] := (stream.tokens.toList.filter (·.decoded.value.kind == .plus)).map (·.decoded.span)
    | Concrete.CheckAnswer.fail (s!"expected one addition token in file {index}")
  let .ok parsed := r.parser.run stream
    | Concrete.CheckAnswer.fail (s!"registered parser refused file {index}")
  let .inl tree := cast (ConcreteSpec.StageGrammar.sliceGrammarStartShape _) parsed.tree
    | Concrete.CheckAnswer.fail (s!"registered parser returned no syntax tree for file {index}")
  let [leaf] := plusLeaves tree
    | Concrete.CheckAnswer.fail (s!"expected one addition leaf in the parse tree of file {index}")
  let .ok pending := r.elaborator.run parsed
    | Concrete.CheckAnswer.fail (s!"registered elaborator refused file {index}")
  let .pending _ (.zero program) _ := pending
    | Concrete.CheckAnswer.fail (s!"registered elaborator gave no Slice 0 program for file {index}")
  let [.ret (.add _ _ operator) statement] := program.body
    | Concrete.CheckAnswer.fail (s!"expected one return addition in file {index}")
  let .ok admitted := r.admission.run pending
    | Concrete.CheckAnswer.fail (s!"registered admission refused file {index}")
  let adds := admitted.core.machineProgram.operations.filterMap fun (site, op) =>
    match op with
    | .expression (.add ..) => some site
    | _ => none
  let [site] := adds
    | Concrete.CheckAnswer.fail (s!"expected one admitted Core addition in file {index}")
  let some origin := admitted.core.machineProgram.origins.find? (·.1 == site)
    | Concrete.CheckAnswer.fail (s!"the admitted Core addition of file {index} has no origin")
  let ast := ConcreteSpec.StageInterface.surfaceFileSpan operator
  unless decide (token = leaf ∧ leaf = ast ∧ ast = origin.2.lexical ∧ statement.fileId = fileId ∧
      token.file = fileId) do
    Concrete.CheckAnswer.fail (s!"the registered front end changed the operator's source span in file {index}")
  return token

private def checkCompilerFiles : Concrete.CheckAnswer.Check Unit := do
  let source := SourceText.ofBytes "fn main() -> u8 { return 20 + 22; }".toUTF8.data.toList
  let project ← loadFiles 2 source
  let edited := SourceText.ofBytes "fn main() -> u8 { return 20 + 23; }".toUTF8.data.toList
  let editedProject ← loadFiles 2 edited
  if ((Concrete.Stages.Input.resolve project ⟨2⟩).bind registeredSites).isOk then
    Concrete.CheckAnswer.fail ("compiler accepted an out-of-range file ID")
  let mut sites := []
  for index in [:2] do
    let fileId : FileId := ⟨index⟩
    let .ok input := Concrete.Stages.Input.resolve project fileId
      | Concrete.CheckAnswer.fail (s!"loader refused file {index}")
    let .ok table := registeredSites input
      | Concrete.CheckAnswer.fail (s!"compiler refused file {index}")
    let #[entry] := table
      | Concrete.CheckAnswer.fail (s!"expected one addition site in file {index}")
    let front ← checkFrontSpans input fileId index
    let op := entry.origin.lexical
    unless decide (front = op) do
      Concrete.CheckAnswer.fail ("the pipeline changed the operator's source span after admission")
    let some projected := originSpan project op
      | Concrete.CheckAnswer.fail ("operator range could not be projected")
    let some bound := bindSource project project projected
      | Concrete.CheckAnswer.fail ("operator range could not be bound")
    -- Reissuing the raw range in the edited table reproduces the old false acceptance.
    let some reissued := projectSpanAt editedProject op.file op.startOffset op.endOffset
      | Concrete.CheckAnswer.fail ("edited fixture changed the operator range")
    unless decide (reissued.toSpan = projected.toSpan) &&
        (bindSource editedProject editedProject reissued).isSome do
      Concrete.CheckAnswer.fail ("edited fixture did not reproduce raw-range rebinding")
    unless (bindSource project editedProject projected).isNone do
      Concrete.CheckAnswer.fail ("compiled operator span rebound to changed bytes at the same path")
    checkCarrierProject input editedProject op
    let expected ← pathFor index
    unless decide (bound.path = expected) do
      Concrete.CheckAnswer.fail ("operator site did not resolve to its issuing file and coordinates")
    sites := op :: sites
  let [second, first] := sites | Concrete.CheckAnswer.fail ("missing operator sites")
  unless decide (first ≠ second ∧ first.startOffset = second.startOffset ∧
      first.endOffset = second.endOffset ∧ first.line = second.line ∧ first.col = second.col) do
    Concrete.CheckAnswer.fail ("identical text in different files must have distinct operator spans")

private def checkSingleFile : Concrete.CheckAnswer.Check Unit := do
  let source := "fn main() -> u8 { return 20 + 22; }".toUTF8
  let edited := "fn main() -> u8 { return 20 + 23; }".toUTF8
  let .ok input := Concrete.Stages.Input.load "main.con" source
    | Concrete.CheckAnswer.fail ("single-file loader refused the source")
  let .ok replacement := Concrete.Stages.Input.load "main.con" edited
    | Concrete.CheckAnswer.fail ("single-file loader refused the edited source")
  let .ok table := registeredSites input
    | Concrete.CheckAnswer.fail ("compiler refused the single-file source")
  let some entry := table[0]?
    | Concrete.CheckAnswer.fail ("single-file compile lost the operator site")
  let some span := originSpan input.project entry.origin.lexical
    | Concrete.CheckAnswer.fail ("single-file compile lost the operator's coordinates")
  unless (bindSource input.project input.project span).isSome &&
      (bindSource input.project replacement.project span).isNone do
    Concrete.CheckAnswer.fail ("single-file compile lost the issuing source bytes")
  checkCarrierProject input replacement.project entry.origin.lexical

private def checkSpan {project : Project} (id : FileId) (offset : Nat)
    (result : Option (ScopedSpan project)) : Concrete.CheckAnswer.Check (ScopedSpan project) := do
  let some span := result
    | Concrete.CheckAnswer.fail (s!"missing span at file {id.index}, byte {offset}")
  let expected : Span :=
    ⟨id, offset, offset + 1, Nat.le_succ _, 1, offset + 1, Nat.zero_lt_succ _, Nat.zero_lt_succ _⟩
  unless decide (span.toSpan = expected) do
    Concrete.CheckAnswer.fail (s!"incorrect span at file {id.index}, byte {offset}")
  return span

private instance : MonadTick (StateM Nat) where
  tick := modify (· + 1)

-- The counting and production instantiations use the same definitions.
example (file : File) (offset : Nat) (bounded : offset ≤ file.length) :
    file.positionAt offset bounded =
      (File.indexedCoordinate (m := Id) file offset bounded).val := rfl

example (project : Project) (path : SourcePath) :
    project.findId path = project.findIdM (m := Id) path := rfl

example (project : Project) (id : FileId) (start stop : Nat) :
    projectSpanAt project id start stop = projectSpanAtM (m := Id) project id start stop := rfl

example (project : Project) (path : SourcePath) (start stop : Nat) :
    projectSpan project path start stop = projectSpanM (m := Id) project path start stop := rfl

-- Both indexed and planted runs use the same per-span budget predicate.
private def checkWork {project : Project} (id : FileId) (offset budget : Nat)
    (result : Option (ScopedSpan project) × Nat) : Concrete.CheckAnswer.Check Bool := do
  discard (checkSpan id offset result.1)
  return result.2 ≤ budget

private def spanWork (project : Project) (size : Nat) (planted : Bool) : Concrete.CheckAnswer.Check Unit := do
  let mut total := 0
  let mut rejected := 0
  for offset in [:size] do
    -- Substitute the counted reference fold at the production issuer’s coordinate access.
    let issue : StateM Nat (Option (ScopedSpan project)) := if planted then
      projectSpanAtM project ⟨0⟩ offset (offset + 1) File.prefixCoordinate
    else
      projectSpanAtM project ⟨0⟩ offset (offset + 1)
    let result := issue.run 0
    if planted then
      let expected := offset + 1
      unless result.2 == expected do
        Concrete.CheckAnswer.fail (s!"prefix scan charged {result.2} reads at {offset}, expected {expected}")
    unless ← checkWork ⟨0⟩ offset 2 result do
      rejected := rejected + 1
    total := total + result.2
  let expectedRejected := if planted then size - 2 else 0
  unless rejected == expectedRejected do
    Concrete.CheckAnswer.fail (s!"span work budget rejected {rejected}/{size}, expected {expectedRejected}")
  unless planted || total == 2 * size do
    Concrete.CheckAnswer.fail (s!"indexed span issuance charged {total} reads, expected {2 * size}")
  IO.println s!"span work (planted={planted}, {size} spans): {total} operations, {rejected} over budget"

-- Replay the former first-match lookup through the same indexed read primitive.
private def scanProject {m : Type → Type} [Monad m] [MonadTick m]
    (project : Project) (path : SourcePath) (index : Nat) : Nat → m (Option FileId)
  | 0 => pure none
  | fuel + 1 => do
    if bounded : index < project.entries.size then
      let entry ← readArray project.entries index bounded
      if entry.val.path = path then return some ⟨index⟩
      scanProject project path (index + 1) fuel
    else return none

private def projectWork (project : Project) (paths : Array SourcePath) (planted : Bool) : Concrete.CheckAnswer.Check Unit := do
  let mut total := 0
  let mut rejected := 0
  for index in [:paths.size] do
    let some path := paths[index]? | Concrete.CheckAnswer.fail ("missing fixture path")
    let issue : StateM Nat (Option (ScopedSpan project)) := if planted then
      projectSpanM project path 0 1 (fun query => scanProject project query 0 project.entries.size)
    else
      projectSpanM project path 0 1
    let result := issue.run 0
    -- For file<n>.con, the seven letters each have one edge, with a possible
    -- second root edge. Each remaining byte has at most ten digits and a dot
    -- to compare. Also charge nodes, including the terminal, and both table reads.
    let bytes := path.raw.bytes.length
    let budget := bytes + 8 + 11 * (bytes - 7) + 3
    unless ← checkWork ⟨index⟩ 0 budget result do
      rejected := rejected + 1
    total := total + result.2
  let controlRejected := paths.size / 2 < rejected
  unless (if planted then controlRejected else rejected == 0) do
    Concrete.CheckAnswer.fail (s!"path work budget rejected {rejected}/{paths.size} (planted={planted})")
  IO.println s!"path work (planted={planted}, {paths.size} spans): {total} operations, {rejected} over budget"

private def checkDistinctPrefix (project : Project) (id : FileId) (last missing : SourcePath) : Concrete.CheckAnswer.Check Unit := do
  let result := (projectSpanM (m := StateM Nat) project last 0 1).run 0
  -- Two root edges and one edge for each remaining byte.
  let budget := 2 * last.raw.bytes.length + 4
  unless ← checkWork id 0 budget result do
    Concrete.CheckAnswer.fail (s!"distinct-prefix lookup charged {result.2}, budget {budget}")
  let (absent, work) := (project.findIdM (m := StateM Nat) missing).run 0
  unless absent.isNone && work == 3 do
    Concrete.CheckAnswer.fail (s!"absent-prefix lookup charged {work}, expected a root visit and two comparisons")
  IO.println s!"distinct/absent prefix: {result.2}/{work} operations with {project.entries.size} files"

-- Plant the root list produced when insertion keeps replaced edges.
private def checkDuplicateEdges (count : Nat) : Concrete.CheckAnswer.Check Unit := do
  let edges := List.replicate count ('f'.toNat, 0) ++ [('z'.toNat, count)]
  let (slot, work) := (lookupEdgeM (m := StateM Nat) 'z'.toNat edges).run 0
  unless slot == some count && work == count + 1 && work > 2 do
    Concrete.CheckAnswer.fail (s!"duplicate-prefix edge scan charged {work}, expected {count + 1}")

def main : IO UInt32 := Concrete.CheckAnswer.check do
  checkLexer
  checkCompilerFiles
  checkSingleFile
  let short := loadProject [97]
  let long := loadProject (List.replicate 32768 97)
  let small ← checkSpan ⟨0⟩ 0 (projectSpanAt short ⟨0⟩ 0 1)
  let large ← checkSpan ⟨0⟩ 0 (projectSpanAt long ⟨0⟩ 0 1)
  unless decide (small.toSpan = large.toSpan) && reprStr small == reprStr large do
    Concrete.CheckAnswer.fail ("the span payload changed when the file grew")
  spanWork long 2048 false
  spanWork long 16384 false
  spanWork long 512 true
  spanWork long 4096 true
  let last ← fixturePath "z.con"
  let missing ← fixturePath "missing.con"
  let few ← loadFiles 128 (.ofBytes [97]) [last]
  let many ← loadFiles 1024 (.ofBytes [97]) [last]
  projectWork few ((few.entries.extract 0 128).map File.path) false
  projectWork many ((many.entries.extract 0 1024).map File.path) false
  projectWork few ((few.entries.extract 0 128).map File.path) true
  projectWork many ((many.entries.extract 0 256).map File.path) true
  checkDistinctPrefix few ⟨128⟩ last missing
  checkDistinctPrefix many ⟨1024⟩ last missing
  checkDuplicateEdges 1024
