import Concrete.BIR.Evaluate

/-!
# Canonical text of a registered BIR carrier

The registered BIR carrier has no `Repr` (its operation family is an index). This rendering
spells every field the carrier's semantics and later stages read, in order, so that two
independent builds can be compared byte for byte (`repro_compare.py`).

`scripts/checks/compiler/slice0_bir.lean` writes it for each source fixture. Evidence digests do
not read it: they hash the carrier's canonical encoding (`Evidence.Wire.Canonical.payload`, with the
instances of `Concrete.Evidence.Carriers`).
-/

namespace Concrete.BIR

section BIRText
open Concrete.Interfaces

deriving instance Repr for ConcreteSpec.StageInterface.EarlyTy
deriving instance Repr for ConcreteSpec.StageInterface.Operator

private abbrev STy := (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Ty
private abbrev SLang := sliceLoweringLanguage ConcreteSpec.StageInterface.slice0

private def tyText (t : STy) : String := @reprStr ConcreteSpec.StageInterface.EarlyTy _ t

private def placeText {ty : STy} (p : Place STy ty) : String :=
  s!"%{p.root.id}{(p.path.map reprStr)}"

private def readText {ty : STy} : SSARead STy SLang.literal ty → String
  | .value v => s!"v{v.id}"
  | .literal l => s!"lit{l.encoding}"

private def destText {ty : STy} : SSADest STy ty → String
  | .reg v => s!"v{v.id}"
  | .place p => placeText p

private def argsText {tys : List STy} : Args (SSARead STy SLang.literal) tys → List String
  | .nil => []
  | .cons a rest => readText a :: argsText rest

private def checkText (c : OperationCheck) : String :=
  s!"check {c.discriminator} {reprStr c.trap} " ++
    match c.disposition with
    | .residual => "residual"
    | .discharged => "discharged"

private def instText : SSAInst SLang → String
  | .op (opcode := o) (types := ts) (ty := t) dst _ args checks addresses =>
    s!"op {reprStr o} {ts.map tyText} -> {tyText t} {destText dst} {argsText args} " ++
      s!"{checks.map checkText} {addresses.map (fun a => s!"{tyText a.1}:{placeText a.2}")}"
  | .addWithOverflow t dst flag l r =>
    s!"addWithOverflow {reprStr t} {destText dst} {destText flag} {readText l} {readText r}"
  | .destructure (ty := ty) src bindings =>
    let source := match src with
      | .register v => s!"v{v.id}"
      | .materialized p => placeText p
    s!"destructure {tyText ty} {source} " ++
      s!"{bindings.map (fun (f, d) => s!"{reprStr f}={tyText d.1}:{destText d.2}")}"
  | .assign (ty := ty) dst src => s!"assign {tyText ty} {placeText dst} {readText src}"
  | .beginLifetime p => s!"beginLifetime %{p.id}"
  | .endLifetime p => s!"endLifetime %{p.id}"
  | .call callee dst args checks =>
    s!"call {reprStr callee} {dst.map (fun d => s!"{tyText d.1}:{destText d.2}")} " ++
      s!"{args.map (fun a => s!"{tyText a.1}:{readText a.2}")} {checks.map checkText}"

private def syntheticText : SyntheticInst SLang → String
  | .transfer dests args =>
    s!"transfer {dests.map (fun d => s!"{tyText d.1}:{placeText d.2}")} " ++
      s!"{args.map (fun a => s!"{tyText a.1}:{readText a.2}")}"
  | .load mode (ty := ty) dst src => s!"load {reprStr mode} {tyText ty} v{dst.id} {placeText src}"

private def opText : SSAOp SLang → String
  | .located origin i => s!"{reprStr origin} {instText i}"
  | .synthetic site i => s!"{reprStr site} {syntheticText i}"

private def edgeText (e : CFGEdge (Sigma (SSARead STy SLang.literal))) : String :=
  s!"b{e.target.id}{e.arguments.map (fun a => s!"{tyText a.1}:{readText a.2}")}"

private def termText : BIRTerm (Sigma (SSARead STy SLang.literal)) (SSARead STy SLang.literal SLang.bool) → String
  | .jump e => s!"jump {edgeText e}"
  | .branch c y n => s!"branch {readText c} {edgeText y} {edgeText n}"
  | .ret v => s!"ret {v.map (fun a => s!"{tyText a.1}:{readText a.2}")}"
  | .trap entry => s!"trap {entry.index}"

/-- The canonical text of a registered BIR carrier: entry, signatures, every function's local
types and blocks (parameters, located or synthetic operations, terminator, boundary origins),
layouts, the trap table, mutable locals, declarations and the project's file paths. -/
def birText {profile : Concrete.Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) : String :=
  let fns := List.map (fun (fn, locals, graph) =>
    s!"fn {reprStr fn} locals {List.map (fun (p, t) => s!"%{p.id}:{tyText t}") locals} entry b{graph.entry.id}\n" ++
      String.join (graph.blocks.toList.map fun b =>
        s!"  b{b.id.id}{b.params.map (fun p => s!"{tyText p.1}:v{p.2.id}")}\n" ++
          String.join (b.body.map (s!"    {opText ·}\n")) ++
          s!"    {termText b.ending}\n    boundary {b.boundaryOrigins.map reprStr}\n")) bir.functions
  s!"entry {reprStr bir.entry}\n" ++
    s!"signatures {List.map (fun (f, sig) => s!"{reprStr f}:{sig.parameters.map tyText}->{sig.result.map tyText}") bir.signatures}\n" ++
    String.join fns ++
    s!"layouts {reprStr bir.layouts}\n" ++
    s!"sites {bir.sites.toList.map (fun e => s!"{reprStr e.kind} {reprStr e.origin}")}\n" ++
    s!"mutableLocals {List.map (fun (f, (ps : List ConcreteSpec.Core.PlaceId)) => s!"{reprStr f}:{ps.map ConcreteSpec.Core.PlaceId.id}") bir.mutableLocals}\n" ++
    s!"declarations {List.map (fun d => reprStr d.1) bir.declarations}\n" ++
    s!"project {bir.project.entries.toList.map (fun f => f.path.render.text)}\n"

/-- The instruction shape of a registered BIR carrier: per block, its parameters, its
operations without origins (located or synthetic) and its terminator, then the trap table's
kinds and operator line and column. Origins are compared separately where they matter. -/
def birShape {profile : Concrete.Interfaces.Profile}
    (bir : Concrete.BIR.Evaluate.Program ConcreteSpec.StageInterface.slice0 profile) : List String :=
  (List.map (fun (_, _, graph) => graph.blocks.toList.map fun b =>
      s!"b{b.id.id}{b.params.map (fun p => s!"v{p.2.id}")}: " ++
        String.intercalate "; " (b.body.map fun
          | .located _ i => instText i
          | .synthetic _ i => syntheticText i) ++
        s!" | {termText b.ending}") bir.functions).flatten.map (fun line =>
      (line.replace "ConcreteSpec.StageInterface." "").replace "ConcreteSpec.Core." "") ++
    bir.sites.toList.map fun e => s!"site {e.kind.name} {e.origin.lexical.line}:{e.origin.lexical.col}"

end BIRText

end Concrete.BIR
