import ConcreteSpec.Spec.Observation
import ConcreteSpec.Spec.Transition
import ConcreteSpec.Spec.GrammarVocab
import ConcreteSpec.Proofs.Slice1
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Outcome
import ConcreteSpec.Spec.Rep
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.Surface1
import ConcreteSpec.Surface1Elaboration
import ConcreteSpec.Proofs.Surface1Preparation
import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Proofs.Rep
import ConcreteSpec.Spec.Exec

namespace ConcreteSpec.Surface1
open Surface0 (Lexes)
open Core (SiteId SourcePath SourceText)

/-- The executable Core checker and the declarative admission judgment agree once the
independent surface derivation has fixed the elaboration. -/
theorem admitted_iff_check (bytes : ByteArray) (out : Elaborated) :
    Admitted bytes out ↔
      (∃ tokens ast, Lexes bytes tokens ∧ Derives tokens ast ∧ elaborate ast = some out) ∧
      check out.core = true :=
  and_congr_right fun _ => (check_iff out.core).symm

theorem sourcePermitted_iff {src : SourceProgram} {out : Elaborated}
    (h : elaborate src = some out) : SourcePermitted src ↔ Checked out.core := by
  simpa [SourcePermitted, h] using check_iff out.core

/-- Admitted bytes behave at the source-to-Core boundary: the source's checked elaboration
terminates within its straight-line fuel budget, returning a code or reaching the final written
abort at its site. Each conclusion holds with every larger budget. This is not R-0588's
source-to-binary claim (docs/proposals/slice1-spec-plan.md, B1 rows). -/
theorem admitted_behaviour {bytes : ByteArray} {out : Elaborated} (h : Admitted bytes out) :
    ∀ fuel ≥ out.core.body.length + 1,
      (∃ code, run out.core fuel = .done (.returned code)) ∨
      ∃ site span, out.core.ending = .abort site ∧
        WrittenAbort bytes out span ∧ out.sites.getLast? = some (site, span) ∧
        out.sites.lookup site = some span ∧ run out.core fuel = .done (.trapped .abort site) := by
  intro fuel enough
  obtain ⟨o, hexec, hresult⟩ := checked_finishes h.2
  have runAtFuel : run out.core fuel = o :=
    runBody_mono (exec_complete hexec) (exec_ne_outOfFuel hexec) fuel enough
  rcases hresult with ⟨code, rfl⟩ | ⟨site, hs, rfl⟩
  · exact .inl ⟨code, runAtFuel⟩
  · obtain ⟨tokens, ast, hlex, hderive, helab⟩ := h.1
    obtain ⟨span, statement, hwritten, hspan, hlookup⟩ :=
      Proofs.Surface1Preparation.elaborate_abort helab hs
    exact .inr ⟨site, span, hs, ⟨tokens, ast, hlex, hderive, helab, statement, hwritten⟩, hspan,
      hlookup, runAtFuel⟩

/-- At the admitted boundary, the specified abort is reached with any sufficient fuel.
The converse recovers the Core terminator from the outcome. -/
theorem admitted_abort_exact {bytes : ByteArray} {out : Elaborated} (h : Admitted bytes out)
    {fuel : Nat} (enough : out.core.body.length + 1 ≤ fuel) (site : SiteId) :
    run out.core fuel = .done (.trapped .abort site) ↔ out.core.ending = .abort site := by
  refine ⟨runBody_abort_site, ?_⟩
  intro hend
  obtain ⟨_, _, _, _, hrun⟩ := runBody_reaches_finish h.2.2 Corr.nil fuel 0 enough
  change run out.core fuel = _ at hrun
  simpa [hend, finish] using hrun

/-- The hosted observation preserves the returned status with empty stderr, or the exact abort
site with its canonical trap line on descriptor 2 at the written location. -/
theorem admitted_process_result {bytes : ByteArray} {out : Elaborated} (h : Admitted bytes out)
    (path : SourcePath) {fuel : Nat} (enough : out.core.body.length + 1 ≤ fuel) :
    (∃ code : Fin 256, run out.core fuel = .done (.returned code) ∧
      processResult path out (run out.core fuel) = some ⟨code.val, ByteArray.empty, ByteArray.empty⟩) ∨
    ∃ site span, WrittenAbort bytes out span ∧ out.sites.getLast? = some (site, span) ∧
      run out.core fuel = .done (.trapped .abort site) ∧
      processResult path out (run out.core fuel) =
        some ⟨134, ByteArray.empty, (Transition.renderTrapLine .abort
          ⟨site, ⟨path.render.text, span.line, span.column⟩⟩).toUTF8⟩ := by
  rcases admitted_behaviour h fuel enough with ⟨code, hrun⟩ |
      ⟨site, span, _, hwritten, hs, hlookup, hrun⟩
  · refine .inl ⟨code, hrun, ?_⟩
    rw [hrun]
    simp only [processResult, Observe.observe, Transition.projectObservation, ↓reduceIte,
      Option.bind_some, ProcessResult.ofObservation, UInt8.toNat_ofNat_of_lt' code.isLt]
  · refine .inr ⟨site, span, hwritten, hs, hrun, ?_⟩
    rw [hrun]
    simp only [processResult, Observe.observe, Transition.projectObservation, ↓reduceIte,
      Elaborated.resolveSite, hlookup, Option.map_some, Option.bind_some, ProcessResult.ofObservation]
    rfl

/-- Each empty struct has zero payload bytes. Its declared type remains the key for decoding
those bytes, recovering the nominal value. -/
theorem empty_struct_representation {decls : Decls} {name : Name} {decl : StructDecl}
    (hd : findDecl decls name = some decl) (hf : decl.fields = []) :
    Rep.encodeVal (.struct name []) = [] ∧
      Rep.Ty.size decls (.struct name) = some 0 ∧
      Rep.decodeVal decls (.struct name) [] = some (.struct name []) :=
  ⟨rfl, Rep.rep_roundtrip (Rep.RepVal.empty hd hf)⟩

end ConcreteSpec.Surface1

namespace ConcreteSpec.Surface1.Witness
open Surface0 (Span Token TokenValue Terminal TokenStream Tokenizes Position Lexes)
open Core (SiteId SourcePath SourceText)

private def s : Name := ⟨"S"⟩
private def sTy : Ty := .struct s
private def decls : Decls := [⟨s, false, []⟩]
private def slot : Slot := .val (.struct s [])
private def abortSite : SiteId := ⟨0⟩

private def context (used : Bool) : Ctx :=
  [(⟨0⟩, { ty := sTy, live := true, used, known := none })]

theorem live_used_abort :
    BodyOk decls (context true) [] (.abort abortSite) ∧
      bodyOkB decls (context true) [] (.abort abortSite) = true :=
  ⟨bodyOkB_iff.mp rfl, rfl⟩

theorem live_used_return_refused :
    (¬ Discharged decls (context true)) ∧
      (¬ BodyOk decls (context true) [] (.ret (.int .u8 134))) ∧
      bodyOkB decls (context true) [] (.ret (.int .u8 134)) = false :=
  ⟨by decide, fun h => by have := bodyOkB_iff.mpr h; contradiction, rfl⟩

theorem live_unused_abort_refused :
    (¬ BodyOk decls (context false) [] (.abort abortSite)) ∧
      bodyOkB decls (context false) [] (.abort abortSite) = false :=
  ⟨fun h => by have := bodyOkB_iff.mpr h; contradiction, rfl⟩

open Core.Exec in
private abbrev abortOps : Operands where
  Val := Slot
  Expr := Unit
  Ty := Ty
  Store := Unit
  Prim := Empty
  Event := Unit
  unitVal := .val (.scalar (.int .u8 0))
  unitTy := u8
  isCopy := Ty.isCopy decls
  eval := fun _ _ _ => .stuck
  life := fun _ _ => none
  test := fun _ => none
  allows := fun p => nomatch p

open Core.Exec in
private def abortStart : Config abortOps :=
  let cleanup : Core.FnId := ⟨⟨⟨⟨"exec"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"exec"⟩], by decide⟩, ⟨"log"⟩⟩
  ⟨.exec (.abort abortSite), [(⟨0⟩, slot)], (),
    [.scope ⟨0⟩ [] [⟨cleanup, [], ⟨1⟩⟩]]⟩

open Core.Exec in
private def abortFinal : Config abortOps := { abortStart with ctrl := .trapped .abort abortSite }

open Core.Exec in
theorem live_slot_abort_terminal :
    Rules ⟨[]⟩ abortStart none .silent abortFinal ∧
      abortFinal.final? = some (.trapped .abort abortSite) ∧
      step ⟨[]⟩ abortFinal = none :=
  ⟨.abort, rfl, rfl⟩

theorem nonempty_payload_outside_slice (a b c d e f g : Span) (names : List Decl) :
    ¬ DeclsDerive [⟨.fixed .struct_, a⟩, ⟨.name "S", b⟩, ⟨.fixed .lbrace, c⟩,
      ⟨.name "x", d⟩, ⟨.fixed .colon, e⟩, ⟨.fixed .u8, f⟩, ⟨.fixed .rbrace, g⟩] names := by
  intro h
  cases h

private def span : Span := ⟨0, 5, 1, 1, ⟨0⟩⟩

/-- A written program whose locations all sit at `span`; only names and structure matter to
`SourcePermitted`. -/
private def program (decls : List String) (body : List Statement) : SourceProgram :=
  ⟨decls.map (⟨·, span, span⟩), "main", span, body, span⟩

private def int (n : Nat) : Expr := .integer n none span
private def bind (name : String) (tail : LetTail) (rhs : Expr) : Statement :=
  .bind name tail rhs span span span
private def typed (ty : Ty) : LetTail := .typed ty span
private def destructureTail : LetTail := .destructure span
private def retAst (rhs : Expr) : Statement := .ret rhs span span
private def call (name : String) : Statement := .call name span span
private def bindingS : Statement := bind "t" (typed sTy) (.construct "S" span span)
private def takeS : Statement := bind "S" destructureTail (.move "t" span span)
private def ret : Statement := retAst (int 0)

def consumeThenAbortInput : SourceProgram :=
  program ["S"] [bindingS, takeS, call "abort"]

theorem consumeThenAbort : SourcePermitted consumeThenAbortInput := by decide

def freshDestructuringInput : SourceProgram :=
  program ["S"] [bind "S" destructureTail (.construct "S" span span), ret]

theorem freshDestructuring : SourcePermitted freshDestructuringInput := by decide

def wildcardCopyInput : SourceProgram :=
  program [] [bind "_" (typed u8) (int 1), ret]

theorem wildcardCopy : SourcePermitted wildcardCopyInput := by decide

def overflowInput : SourceProgram :=
  program [] [retAst (.add (int 200) (int 56) span)]

theorem overflow : ¬ SourcePermitted overflowInput := by decide

def liveLinearAtReturnInput : SourceProgram :=
  program ["S"] [bindingS, ret]

theorem liveLinearAtReturn : ¬ SourcePermitted liveLinearAtReturnInput := by decide

def codeAfterAbortInput : SourceProgram :=
  program [] [call "abort", ret]

theorem codeAfterAbort : ¬ SourcePermitted codeAfterAbortInput := by decide

def useAfterMoveInput : SourceProgram :=
  program ["S"] [bindingS, takeS, takeS, ret]

theorem useAfterMove : ¬ SourcePermitted useAfterMoveInput := by decide

def otherCallInput : SourceProgram :=
  program [] [call "other"]

theorem otherCall : ¬ SourcePermitted otherCallInput := by decide

def reservedAbortInput : SourceProgram :=
  program [] [bind "abort" (typed u8) (int 1), retAst (.local "abort" span)]

theorem reservedAbort : ¬ SourcePermitted reservedAbortInput := by decide

def localCannotShadowStructInput : SourceProgram :=
  program ["S"] [bind "S" (typed u8) (int 1), retAst (.local "S" span)]

theorem localCannotShadowStruct : ¬ SourcePermitted localCannotShadowStructInput := by decide

def nominalMismatchInput : SourceProgram :=
  program ["S", "T"] [bind "T" destructureTail (.construct "S" span span), ret]

theorem nominalMismatch : ¬ SourcePermitted nominalMismatchInput := by decide

def wildcardLinearInput : SourceProgram :=
  program ["S"] [bind "_" (typed sTy) (.construct "S" span span), ret]

theorem wildcardLinear : ¬ SourcePermitted wildcardLinearInput := by decide

def bareLinearReadInput : SourceProgram :=
  program ["S"] [bindingS, bind "S" destructureTail (.local "t" span), ret]

theorem bareLinearRead : ¬ SourcePermitted bareLinearReadInput := by decide

def moveCopyInput : SourceProgram :=
  program [] [bind "t" (typed u8) (int 1), retAst (.move "t" span span)]

theorem moveCopy : ¬ SourcePermitted moveCopyInput := by decide

def nonSliceTypeInput : SourceProgram :=
  program [] [bind "_" (typed (.scalar (.int .u16))) (int 1), ret]

theorem nonSliceType : ¬ SourcePermitted nonSliceTypeInput := by decide

end ConcreteSpec.Surface1.Witness
