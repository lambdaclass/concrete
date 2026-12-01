import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Outcome
import ConcreteSpec.Spec.Scalar

/-!
# Execution, calls and cleanup

PROPOSED: not normative until Core freeze. Authority is `docs/decisions.md`:

* #decided-2026-11-05-core, Q9.1–Q9.4: ANF, fresh locals, structured exits,
  condition-region loops; Q9.8: nested defers, late reads and reverse cleanup;
  Q9.9–Q9.10: clock-indexed execution and ghost instrumentation;
  Q2.1, Q2.3, Q2.6–Q2.8 and Q3.8: separate storage teardown, ordered consuming
  destruction, ordinary partial correctness and zero-sized obligations.
* #decided-2026-11-08-language-revisions: ordinary first parameters, no receiver.
* #decided-2026-11-02-authority, rule 10; #od68, #od69 and
  #decided-2026-11-02-audit: terminal abort, no unwinding after a trap.
* #od60 and #decided-2026-11-08-language-revisions: the single ordinary
  consuming destruction function, returning Unit.
* #decided-project-no-hidden-traps: plain arithmetic needs safety evidence;
  this raw executor does not claim that its demo programs pass the checker.
* #foundation-q16: lawful primitive contracts, unknown operations refused.
* #decided-2026-11-13-lifecycle-refusal: optional lifecycle admission at every
  site, including function end and final scope exit; refusal is unsafe stuckness without reasons,
  never completion, a trap or recoverable failure. Scope teardown only removes
  storage; explicit destruction consumes values. A trapping deferred call stops
  the program without running the remaining defers.

Classification follows docs/decisions.md#decided-2026-11-13-proof-labels.
The examples are kernel-checked computations, not general safety or adequacy
proofs. Those arrive in F09a–F10. No historical review or approval is inherited.

The machine is parameterized by values, operands, types, a shared store and
primitive contracts. It saves caller locals, threads shared state, and unwinds
scope frames from inside out. Every activation installs a `functionEnd` frame
between its body scope and continuation. Both fallthrough and explicit return
admit leave there before finality or caller restoration, using the same rules
for initial and nested calls. A trap remains terminal without unwinding. Defers run newest first, reading operands when
called. Return evaluates its operand before cleanup. Scope exit restricts locals
to their entering identities; it never synthesizes a destructor.

`runFrom` is the only executable fuel/oracle dispatcher. Its report always
retains the exact residual configuration and unused fuel. Finality is checked
before fuel exhaustion. Only an accepted silent or answered transition consumes
one unit. Absent answers, invalid answers and refused continuations retain the
requesting configuration, history and budget. Accepted response events append
in order. A refused response transition does not imply external-effect rollback.

The operand language owns condition testing; the demo's nonzero integer test is
a toy interface instance, not Concrete Boolean encoding (ISS-0069). Scalar
arithmetic is reused from Scalar, identities from Ident and numeric locals and
lookup from Basics. No memory policy is redefined here.
-/

namespace ConcreteSpec.Core.Exec
open ConcreteSpec.Core

/-- How a primitive operation was answered: the event the environment saw, if any, the result, and
the new shared state. -/
structure Answer (Val Event Store : Type) where
  event : Option Event
  result : Except TrapKind Val
  store : Store

/-- A change in the life of locals, which an instrumentation may track (C5): a local is initialized
(by `bind`, by `assign`, or as the result of a call or a primitive operation), an activation starts
with its parameters initialized, the current activation ends, or locals go out of scope. The
machine reports each change to the instance (`Operands.life`), so ownership state can be kept per
activation and a reinitialized local can be told apart from a moved one. -/
inductive Life where
  | bind (x : Var)
  | enter (params : List Var)
  | leave
  | drop (xs : List Var)

/-- What an operand language supplies to the machine. An instance is a lawful extension: the
statements keep their meaning whatever the instance.

- `Val`, `Expr`: values and operands. `eval` evaluates an operand against the locals and the
  shared state: a value and the state after it, a trap, or unsafe stuckness (`Res`). An operand
  has no run-time effect (Core is in A-normal form, Q9.1); the state it returns may differ only in
  instrumentation, such as the ownership state C5 adds, where `move x` marks `x` moved. Erasure
  (C9) removes the instrumentation and must show the erased runs agree.
- `Store`: the shared state, threaded through operands, calls and cleanup.
- `life`: how a change in the life of locals (`Life`) changes the state. Like the state an
  operand returns, it may change only instrumentation; an instance without instrumentation
  ignores it by returning `some st`. `none` refuses the event: execution is stuck, including
  cleanup steps (docs/decisions.md#decided-2026-11-13-lifecycle-refusal).
- `test`: the truth value of a condition (`none`: not a condition; unsafe stuckness).
- `Ty`, `unitTy`, `unitVal`, `isCopy`: the types, `Unit` and its value, and which types are `Copy`
  (a declared and checked instance; the checker owns that check, C9).
- `Prim`, `allows`: the primitive operations and their contracts. `allows p args st a` says that a
  request `p args` in state `st` may be answered by `a`: an event the environment sees (or none,
  for an internal operation such as a memory access), a result (a value or a trap) and the new
  state. An answer outside the contract is never taken (C6): `Step` has no transition for it, so
  an operation with no allowed answer has none. The driver `runFrom` reports an oracle that gives
  no answer (`noAnswer`) apart from one whose answer is refused (`badAnswer`). -/
structure Operands where
  Val : Type
  Expr : Type
  Ty : Type
  Store : Type
  Prim : Type
  Event : Type
  unitVal : Val
  unitTy : Ty
  isCopy : Ty → Bool
  eval : AList Var Val → Store → Expr → Res (Val × Store)
  life : Life → Store → Option Store
  test : Val → Option Bool
  allows : Prim → List Val → Store → Answer Val Event Store → Bool

variable {O : Operands} {V : Type}

/-- A Core statement. Every operation that can fail carries its site (for its trap and its
diagnostics). Locals are fresh identities (Q9.1): `bind` introduces a new one, `assign` changes an
existing one. -/
inductive Stmt (O : Operands) where
  /-- Do nothing. -/
  | skip
  /-- Bind a fresh local to an operand's value. -/
  | bind (x : Var) (e : O.Expr) (site : SiteId)
  /-- Store an operand's value in an existing local (the right-hand side first). -/
  | assign (x : Var) (e : O.Expr) (site : SiteId)
  /-- Run `s`, then `t` if `s` completed normally. -/
  | seq (s t : Stmt O)
  /-- A block: a scope for the locals bound in it and the calls deferred in it. -/
  | block (b : BlockId) (s : Stmt O)
  /-- Register a cleanup call in the innermost block; its operands are read when it runs. -/
  | defer (f : FnId) (args : List O.Expr) (site : SiteId)
  /-- Choose a branch by a condition. -/
  | cond (c : O.Expr) (s t : Stmt O) (site : SiteId)
  /-- The one loop form (Q9.3): condition region `c`, test `test`, body `body`. The region's
  locals are visible to the test, then dropped. -/
  | loop (l : LoopId) (c : Stmt O) (test : O.Expr) (body : Stmt O) (site : SiteId)
  /-- Leave loop `l`. -/
  | brk (l : LoopId)
  /-- Start loop `l` again from its condition region. -/
  | cont (l : LoopId)
  /-- Return an operand's value, evaluated before any scope is left. -/
  | ret (e : O.Expr) (site : SiteId)
  /-- Call `f`; bind the result to `dst`, or drop it (a `Unit` call). -/
  | call (dst : Option Var) (f : FnId) (args : List O.Expr) (site : SiteId)
  /-- A primitive operation of the instance (an environment request, or an internal operation such
  as a memory access); bind its result to `dst`, or drop it. -/
  | prim (dst : Option Var) (p : O.Prim) (args : List O.Expr) (site : SiteId)
  /-- The program's own `abort()`: terminal, no cleanup. -/
  | abort (site : SiteId)

/-- A registered cleanup call: the function and its operands, read when it runs. -/
structure Deferred (O : Operands) where
  f : FnId
  args : List O.Expr
  site : SiteId

/-- The statement a deferred call runs: an ordinary call whose `Unit` result is dropped. -/
def Deferred.stmt (d : Deferred O) : Stmt O := .call none d.f d.args d.site

/-- A structured exit in progress. -/
inductive Exit (V : Type) where
  | brk (l : LoopId)
  | cont (l : LoopId)
  | ret (v : V)
  deriving DecidableEq, Repr

/-- What continues after a cleanup call: the normal end of the block, or an exit. -/
inductive Pending (V : Type) where
  | fall
  | exit (e : Exit V)
  deriving DecidableEq, Repr

/-- A continuation frame: where execution resumes.

- `seq t`: then run `t`.
- `scope b dom defers`: the scope of block `b`. `dom` are the locals visible when it was entered,
  `defers` its registered cleanup calls, newest first.
- `test l c t body site dom`: loop `l`'s condition region is running; then evaluate its test and
  drop the region's locals, keeping those in `dom`, the locals the loop started with.
- `body l c t body site`: loop `l`'s body is running; then start the loop again.
- `resume p`: a cleanup call is running; then continue with `p`.
- `functionEnd`: admit leave for every activation, preserving fallthrough versus return.
- `ret dst caller`: a call is running; on its return, restore the caller's locals and bind the
  result to `dst`. -/
inductive Frame (O : Operands) where
  | seq (t : Stmt O)
  | scope (b : BlockId) (dom : List Var) (defers : List (Deferred O))
  | test (l : LoopId) (c : Stmt O) (t : O.Expr) (body : Stmt O) (site : SiteId) (dom : List Var)
  | body (l : LoopId) (c : Stmt O) (t : O.Expr) (body : Stmt O) (site : SiteId)
  | resume (p : Pending O.Val)
  /-- Every activation admits leave here, before finality or caller restoration. -/
  | functionEnd
  | ret (dst : Option Var) (caller : AList Var O.Val)

/-- What the machine is doing. -/
inductive Ctrl (O : Operands) where
  /-- Run a statement. -/
  | exec (s : Stmt O)
  /-- The current statement completed normally. -/
  | done
  /-- An exit is unwinding the frames. -/
  | exiting (e : Exit O.Val)
  /-- The run trapped: terminal. -/
  | trapped (k : TrapKind) (site : SiteId)
  /-- Initial lifecycle admission was refused; no execution can resume. -/
  | refused

/-- A machine configuration. -/
structure Config (O : Operands) where
  ctrl : Ctrl O
  locals : AList Var O.Val
  store : O.Store
  frames : List (Frame O)

/-- A function: ordinary typed parameters (the first is not special), a result type, the block of
its body, and the body. -/
structure Fn (O : Operands) where
  params : List (Var × O.Ty)
  result : O.Ty
  block : BlockId
  body : Stmt O

/-- A program: its functions, by typed identity. -/
structure Program (O : Operands) where
  fns : AList FnId (Fn O)

/-- How a finished run ended: it completed, it returned a value, or it trapped. -/
inductive Final (V : Type) where
  | normal
  | returned (v : V)
  | trapped (k : TrapKind) (site : SiteId)
  deriving DecidableEq, Repr

/-- The configurations a run ends in. A trap is final whatever frames remain: they are not
unwound. -/
def Config.final? : Config O → Option (Final O.Val)
  | ⟨.done, _, _, []⟩ => some .normal
  | ⟨.exiting (.ret v), _, _, []⟩ => some (.returned v)
  | ⟨.trapped k site, _, _, _⟩ => some (.trapped k site)
  | _ => none

/-- The locals of `L` whose identity is in `dom`: what a scope restores when it is left. -/
def restrict (dom : List Var) (L : AList Var V) : AList Var V :=
  L.filter (fun e => decide (e.1 ∈ dom))

/-- The identities bound in `L`. -/
def dom (L : AList Var V) : List Var := List.map Prod.fst L

/-- Bind a call's or a primitive operation's result to `dst`, a fresh local of the current scope
(as `bind` does), or drop it. -/
def bindDst (dst : Option Var) (v : V) (L : AList Var V) : AList Var V :=
  match dst with
  | none => L
  | some x => (x, v) :: L

/-- The state after `bindDst`: the instrumentation hears of the new local, if there is one. -/
def bindLife (O : Operands) (dst : Option Var) (st : O.Store) : Option O.Store :=
  match dst with
  | none => some st
  | some x => O.life (.bind x) st

/-- The locals of `L` that leaving a scope entered with `dm` drops. -/
def dead (dm : List Var) (L : AList Var V) : List Var := (dom L).filter (fun x => decide (x ∉ dm))

/-- The state after leaving a scope entered with `dm`: the instrumentation hears which locals
went out of scope. -/
def dropOut (O : Operands) (dm : List Var) (L : AList Var O.Val) (st : O.Store) : Option O.Store :=
  O.life (.drop (dead dm L)) st

/-- Evaluate arguments left to right, each in the state the one before it left; the first that
traps (or is stuck) decides. -/
def evalArgs (O : Operands) (L : AList Var O.Val) :
    O.Store → List O.Expr → Res (List O.Val × O.Store)
  | st, [] => .ok ([], st)
  | st, e :: es => (O.eval L st e).bind fun (v, st₁) =>
      (evalArgs O L st₁ es).map fun (vs, st₂) => (v :: vs, st₂)

/-- Register a cleanup call in the innermost scope, through the statements that follow it in that
block. A `defer` anywhere else (directly in a loop's condition region, say) has no meaning; the
checker refuses it. -/
def register (d : Deferred O) : List (Frame O) → Option (List (Frame O))
  | .seq t :: k => (register d k).map (.seq t :: ·)
  | .scope b dom ds :: k => some (.scope b dom (d :: ds) :: k)
  | _ => none

/-- Request continuations are partial: `none` refuses result binding through lifecycle
instrumentation (docs/decisions.md#decided-2026-11-13-lifecycle-refusal: a cleanup step may
be refused, and refusal ends stuck). This is unsafe stuckness, not a different primitive answer or a trap;
`Step.prim` requires success, and `runFrom` reports the requesting configuration as stuck
without accepting the response event when continuation fails. This records no
accepted semantic transition; it does not claim rollback of an external effect
that may already have happened when the oracle produced its response.

What one step does: move to a configuration, or make a request of a primitive operation (its
arguments, its site, the state it is made in, and the configuration each answer leads to). -/
inductive Out (O : Operands) where
  | next (c : Config O)
  | request (p : O.Prim) (args : List O.Val) (site : SiteId) (st : O.Store)
      (k : Answer O.Val O.Event O.Store → Option (Config O))

/-- Continue with an operand's value and the state after it; a trap stops at `site` in the state
before the operand (a trap is terminal, so nothing reads that state's instrumentation again),
stuckness has no step. -/
def onRes (r : Res (V × O.Store)) (site : SiteId) (L : AList Var O.Val) (st : O.Store)
    (k : List (Frame O)) (f : V → O.Store → Option (Out O)) : Option (Out O) :=
  match r with
  | .ok (v, st') => f v st'
  | .trap kd => some (.next ⟨.trapped kd site, L, st, k⟩)
  | .stuck => none

/-- Start the next cleanup call of a scope, then continue with `p`. -/
def startCleanup (L : AList Var O.Val) (st : O.Store) (b : BlockId) (dm : List Var)
    (d : Deferred O) (ds : List (Deferred O)) (p : Pending O.Val) (k : List (Frame O)) : Out O :=
  .next ⟨.exec d.stmt, L, st, .resume p :: .scope b dm ds :: k⟩

/-- One step of an exit `e` unwinding frames `k` with locals `L`: the frame decides, and only a
loop's body frame and a call frame look at the exit itself. -/
def stepExit (L : AList Var O.Val) (st : O.Store) (e : Exit O.Val) :
    List (Frame O) → Option (Out O)
  | .seq _ :: k => some (.next ⟨.exiting e, L, st, k⟩)
  | .scope b dm (d :: ds) :: k => some (startCleanup L st b dm d ds (.exit e) k)
  | .scope _ dm [] :: k => (dropOut O dm L st).map fun st' => .next ⟨.exiting e, restrict dm L, st', k⟩
  | .test _ _ _ _ _ dm :: k => (dropOut O dm L st).map fun st' => .next ⟨.exiting e, restrict dm L, st', k⟩
  | .body l cr t b site :: k => match e with
    | .brk l' =>
      if l' = l then some (.next ⟨.done, L, st, k⟩) else some (.next ⟨.exiting e, L, st, k⟩)
    | .cont l' =>
      if l' = l then some (.next ⟨.exec (.loop l cr t b site), L, st, k⟩)
      else some (.next ⟨.exiting e, L, st, k⟩)
    | .ret _ => some (.next ⟨.exiting e, L, st, k⟩)
  | .functionEnd :: k => match e with
    | .ret _ => (O.life .leave st).map fun st' => .next ⟨.exiting e, L, st', k⟩
    | _ => none
  | .ret dst caller :: k => match e with
    | .ret v => (bindLife O dst st).map fun st'' => .next ⟨.done, bindDst dst v caller, st'', k⟩
    | _ => none
  | .resume _ :: _ => none
  | [] => none

/-- The single machine dispatcher. `none` means finality or unsafe stopping.
The optional evaluator defaults to `O.eval`; substitution tests replace it uniformly,
including argument lists, without copying the dispatcher. -/
def step (P : Program O) (c : Config O)
    (evaluate : AList Var O.Val → O.Store → O.Expr → Res (O.Val × O.Store) := O.eval) :
    Option (Out O) :=
  let L := c.locals
  let st := c.store
  match c.ctrl, c.frames with
  -- running a statement
  | .exec .skip, k => some (.next ⟨.done, L, st, k⟩)
  | .exec (.bind x e site), k => onRes (evaluate L st e) site L st k fun v st' =>
      (O.life (.bind x) st').map fun st'' => .next ⟨.done, (x, v) :: L, st'', k⟩
  | .exec (.assign x e site), k => onRes (evaluate L st e) site L st k fun v st' =>
      (AList.lookup L x).bind fun _ =>
        (O.life (.bind x) st').map fun st'' =>
          .next ⟨.done, AList.update L x (fun _ => v), st'', k⟩
  | .exec (.seq s t), k => some (.next ⟨.exec s, L, st, .seq t :: k⟩)
  | .exec (.block b s), k => some (.next ⟨.exec s, L, st, .scope b (dom L) [] :: k⟩)
  | .exec (.defer f args site), k =>
      (register ⟨f, args, site⟩ k).map fun k' => .next ⟨.done, L, st, k'⟩
  | .exec (.cond e s t site), k => onRes (evaluate L st e) site L st k fun v st' =>
      (O.test v).map fun b => .next ⟨.exec (if b then s else t), L, st', k⟩
  | .exec (.loop l cr t b site), k =>
      some (.next ⟨.exec cr, L, st, .test l cr t b site (dom L) :: k⟩)
  | .exec (.brk l), k => some (.next ⟨.exiting (.brk l), L, st, k⟩)
  | .exec (.cont l), k => some (.next ⟨.exiting (.cont l), L, st, k⟩)
  | .exec (.ret e site), k => onRes (evaluate L st e) site L st k fun v st' =>
      some (.next ⟨.exiting (.ret v), L, st', k⟩)
  | .exec (.call dst f args site), k => onRes (evalArgs { O with eval := evaluate } L st args) site L st k fun vs st' =>
      (AList.lookup P.fns f).bind fun fn =>
        if fn.params.length = vs.length then
          (O.life (.enter (fn.params.map Prod.fst)) st').map fun st'' =>
            .next ⟨.exec fn.body, (fn.params.map Prod.fst).zip vs, st'',
              .scope fn.block (fn.params.map Prod.fst) [] :: .functionEnd :: .ret dst L :: k⟩
        else none
  | .exec (.prim x p args site), k => onRes (evalArgs { O with eval := evaluate } L st args) site L st k fun vs st' =>
      some (.request p vs site st' fun a => match a.result with
        | .ok v => (bindLife O x a.store).map fun st' => ⟨.done, bindDst x v L, st', k⟩
        | .error kd => some ⟨.trapped kd site, L, a.store, k⟩)
  | .exec (.abort site), k => some (.next ⟨.trapped .abort site, L, st, k⟩)
  -- a statement completed normally
  | .done, .seq t :: k => some (.next ⟨.exec t, L, st, k⟩)
  | .done, .scope b dm (d :: ds) :: k => some (startCleanup L st b dm d ds .fall k)
  | .done, .scope _ dm [] :: k => (dropOut O dm L st).map fun st' => .next ⟨.done, restrict dm L, st', k⟩
  | .done, .test l cr t b site dm :: k => onRes (evaluate L st t) site L st k fun v st' =>
      (O.test v).bind fun go =>
        (dropOut O dm L st').map fun st'' =>
          if go then .next ⟨.exec b, restrict dm L, st'', .body l cr t b site :: k⟩
          else .next ⟨.done, restrict dm L, st'', k⟩
  | .done, .body l cr t b site :: k => some (.next ⟨.exec (.loop l cr t b site), L, st, k⟩)
  | .done, .resume .fall :: k => some (.next ⟨.done, L, st, k⟩)
  | .done, .resume (.exit e) :: k => some (.next ⟨.exiting e, L, st, k⟩)
  -- a function body that ends without `return`: only a `Unit` function may (the checker refuses
  -- any other, C9), and its result is `()`
  | .done, .functionEnd :: k =>
      (O.life .leave st).map fun st' => .next ⟨.done, L, st', k⟩
  | .done, .ret dst caller :: k =>
      (bindLife O dst st).map fun st'' => .next ⟨.done, bindDst dst O.unitVal caller, st'', k⟩
  | .done, [] => none
  -- an exit unwinding
  | .exiting e, k => stepExit L st e k
  -- a trap is terminal
  | .trapped .., _ => none
  | .refused, _ => none

/-- A step's label: silent, or an event the environment saw. -/
inductive Label (O : Operands) where
  | silent
  | emit (ev : O.Event)

/-- The label of an answer: its event, if it has one. -/
def Answer.label (a : Answer O.Val O.Event O.Store) : Label O :=
  match a.event with
  | none => .silent
  | some ev => .emit ev

/-- The events a label contributes to a trace. -/
def Label.events : Label O → List O.Event
  | .silent => []
  | .emit ev => [ev]

/-- The labeled single-step relation: a step of the machine itself (silent), or a primitive
operation answered within its contract (labeled with the answer's event, if any). -/
inductive Step (P : Program O) : Config O → Label O → Config O → Prop where
  | silent {c c'} : step P c = some (.next c') → Step P c .silent c'
  | prim {c c' p vs site st k a} : step P c = some (.request p vs site st k) →
      O.allows p vs st a = true → k a = some c' → Step P c a.label c'

/-! ## Independent operational rules

These rules specify exactly one machine transition, retaining the external answer as an
input index. They do not invoke the executable dispatcher, its continuations, or its semantic
helpers. Argument evaluation and defer registration have their own inductive judgments;
operand evaluation, tests, lifecycle admission and primitive admission are the `Operands`
interface. List and association-list operations below describe the configuration's data.
No rule applies to a final or stuck configuration. In particular, a refused lifecycle event
has no transition (docs/decisions.md#decided-2026-11-13-lifecycle-refusal).
-/

/-- Left-to-right argument evaluation, independent of `evalArgs`. Stuck operands propagate
stuckness. Traps carry no updated store; the transition rules retain the source store. -/
inductive Arguments (O : Operands) (L : AList Var O.Val) :
    O.Store → List O.Expr → Res (List O.Val × O.Store) → Prop where
  | nil {st} : Arguments O L st [] (.ok ([], st))
  | cons {st e v st₁ es vs st₂} : O.eval L st e = .ok (v, st₁) →
      Arguments O L st₁ es (.ok (vs, st₂)) →
      Arguments O L st (e :: es) (.ok (v :: vs, st₂))
  | headTrap {st e kd es} : O.eval L st e = .trap kd →
      Arguments O L st (e :: es) (.trap kd)
  | tailTrap {st e v st₁ es kd} : O.eval L st e = .ok (v, st₁) →
      Arguments O L st₁ es (.trap kd) → Arguments O L st (e :: es) (.trap kd)

  | headStuck {st e es} : O.eval L st e = .stuck →
      Arguments O L st (e :: es) .stuck
  | tailStuck {st e v st₁ es} : O.eval L st e = .ok (v, st₁) →
      Arguments O L st₁ es .stuck → Arguments O L st (e :: es) .stuck

/-- Defer registration traverses sequencing frames and stops at the innermost scope. -/
inductive Registered (d : Deferred O) : List (Frame O) → List (Frame O) → Prop where
  | scope {b dm ds k} : Registered d (.scope b dm ds :: k) (.scope b dm (d :: ds) :: k)
  | seq {t k k'} : Registered d k k' → Registered d (.seq t :: k) (.seq t :: k')

/-- Result destination binding, including lifecycle admission for a fresh local. -/
inductive Destination (O : Operands) : Option Var → O.Val → AList Var O.Val → O.Store →
    AList Var O.Val → O.Store → Prop where
  | discard {v L st} : Destination O none v L st L st
  | bind {x v L st st'} : O.life (.bind x) st = some st' →
      Destination O (some x) v L st ((x, v) :: L) st'

/-- Normative answer-indexed small-step rules. Each constructor describes one statement or
continuation case directly; `none` is an internal transition and `some a` consumes exactly `a`.
Errors trap at the statement site; traps during a condition test discard its test frame, as
in the existing small-step machine. -/
inductive Rules (P : Program O) : Config O → Option (Answer O.Val O.Event O.Store) →
    Label O → Config O → Prop where
  | skip {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} :
      Rules P ⟨.exec .skip, L, st, k⟩ none .silent ⟨.done, L, st, k⟩
  | bind {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {x : Var} {e : O.Expr}
      {site : SiteId} {v : O.Val} {st₁ : O.Store} {st₂ : O.Store} :
      O.eval L st e = .ok (v, st₁) →
      O.life (.bind x) st₁ = some st₂ →
      Rules P ⟨.exec (.bind x e site), L, st, k⟩ none .silent ⟨.done, ((x, v) :: L), st₂, k⟩
  | assign {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {x : Var} {e : O.Expr}
      {site : SiteId} {v : O.Val} {old : O.Val} {st₁ : O.Store} {st₂ : O.Store} :
      O.eval L st e = .ok (v, st₁) →
      AList.lookup L x = some old →
      O.life (.bind x) st₁ = some st₂ →
      Rules P ⟨.exec (.assign x e site), L, st, k⟩ none .silent ⟨.done, (AList.update L x (fun _ => v)),
        st₂, k⟩
  | seq {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {s : Stmt O} {t : Stmt O} :
      Rules P ⟨.exec (.seq s t), L, st, k⟩ none .silent ⟨.exec s, L, st, .seq t :: k⟩
  | block {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {b : BlockId} {s : Stmt O} :
      Rules P ⟨.exec (.block b s), L, st, k⟩ none .silent ⟨.exec s, L, st, .scope b (List.map Prod.fst L)
        [] :: k⟩
  | defer {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {f : FnId} {args : List O.Expr}
      {site : SiteId} {k' : List (Frame O)} :
      Registered ⟨f, args, site⟩ k k' →
      Rules P ⟨.exec (.defer f args site), L, st, k⟩ none .silent ⟨.done, L, st, k'⟩
  | condtrue {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {e : O.Expr} {yes : Stmt O}
      {no : Stmt O} {site : SiteId} {v : O.Val} {st₁ : O.Store} :
      O.eval L st e = .ok (v, st₁) →
      O.test v = some true →
      Rules P ⟨.exec (.cond e yes no site), L, st, k⟩ none .silent ⟨.exec yes, L, st₁, k⟩
  | condfalse {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {e : O.Expr} {yes : Stmt O}
      {no : Stmt O} {site : SiteId} {v : O.Val} {st₁ : O.Store} :
      O.eval L st e = .ok (v, st₁) →
      O.test v = some false →
      Rules P ⟨.exec (.cond e yes no site), L, st, k⟩ none .silent ⟨.exec no, L, st₁, k⟩
  | loop {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} :
      Rules P ⟨.exec (.loop l cr test body site), L, st, k⟩ none .silent ⟨.exec cr, L, st, .test l cr
        test body site (List.map Prod.fst L) :: k⟩
  | brk {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} :
      Rules P ⟨.exec (.brk l), L, st, k⟩ none .silent ⟨.exiting (.brk l), L, st, k⟩
  | cont {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} :
      Rules P ⟨.exec (.cont l), L, st, k⟩ none .silent ⟨.exiting (.cont l), L, st, k⟩
  | ret {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {e : O.Expr} {site : SiteId}
      {v : O.Val} {st₁ : O.Store} :
      O.eval L st e = .ok (v, st₁) →
      Rules P ⟨.exec (.ret e site), L, st, k⟩ none .silent ⟨.exiting (.ret v), L, st₁, k⟩
  | call {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {dst : Option Var} {f : FnId}
      {args : List O.Expr} {site : SiteId} {vs : List O.Val} {st₁ : O.Store} {st₂ : O.Store} {fn : Fn O} :
      Arguments O L st args (.ok (vs, st₁)) →
      AList.lookup P.fns f = some fn →
      fn.params.length = vs.length →
      O.life (.enter (fn.params.map Prod.fst)) st₁ = some st₂ →
      Rules P ⟨.exec (.call dst f args site), L, st, k⟩ none .silent ⟨.exec fn.body, ((fn.params.map
        Prod.fst).zip vs), st₂, .scope fn.block (fn.params.map Prod.fst) [] :: .functionEnd :: .ret dst L :: k⟩
  | bindTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {x : Var} {e : O.Expr}
      {site : SiteId} {kd : TrapKind} :
      O.eval L st e = .trap kd →
      Rules P ⟨.exec (.bind x e site), L, st, k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | assignTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {x : Var} {e : O.Expr}
      {site : SiteId} {kd : TrapKind} :
      O.eval L st e = .trap kd →
      Rules P ⟨.exec (.assign x e site), L, st, k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | condTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {e : O.Expr} {yes : Stmt O}
      {no : Stmt O} {site : SiteId} {kd : TrapKind} :
      O.eval L st e = .trap kd →
      Rules P ⟨.exec (.cond e yes no site), L, st, k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | retTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {e : O.Expr} {site : SiteId}
      {kd : TrapKind} :
      O.eval L st e = .trap kd →
      Rules P ⟨.exec (.ret e site), L, st, k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | callTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {dst : Option Var} {f : FnId}
      {args : List O.Expr} {site : SiteId} {kd : TrapKind} :
      Arguments O L st args (.trap kd) →
      Rules P ⟨.exec (.call dst f args site), L, st, k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | primTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {dst : Option Var} {p : O.Prim}
      {args : List O.Expr} {site : SiteId} {kd : TrapKind} :
      Arguments O L st args (.trap kd) →
      Rules P ⟨.exec (.prim dst p args site), L, st, k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | primOk {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {dst : Option Var} {p : O.Prim}
      {args : List O.Expr} {site : SiteId} {vs : List O.Val} {st₁ : O.Store} {st₂ : O.Store}
      {a : Answer O.Val O.Event O.Store} {v : O.Val} {L' : AList Var O.Val} :
      Arguments O L st args (.ok (vs, st₁)) →
      O.allows p vs st₁ a = true →
      a.result = .ok v →
      Destination O dst v L a.store L' st₂ →
      Rules P ⟨.exec (.prim dst p args site), L, st, k⟩ (some a) a.label ⟨.done, L', st₂, k⟩
  | primError {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {dst : Option Var} {p : O.Prim}
      {args : List O.Expr} {site : SiteId} {vs : List O.Val} {st₁ : O.Store}
      {a : Answer O.Val O.Event O.Store} {kd : TrapKind} :
      Arguments O L st args (.ok (vs, st₁)) →
      O.allows p vs st₁ a = true →
      a.result = .error kd →
      Rules P ⟨.exec (.prim dst p args site), L, st, k⟩ (some a) a.label ⟨.trapped kd site, L, a.store,
        k⟩
  | abort {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {site : SiteId} :
      Rules P ⟨.exec (.abort site), L, st, k⟩ none .silent ⟨.trapped .abort site, L, st, k⟩
  | doneSeq {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {t : Stmt O} :
      Rules P ⟨.done, L, st, .seq t :: k⟩ none .silent ⟨.exec t, L, st, k⟩
  | doneCleanup {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {b : BlockId} {dm : List Var}
      {d : Deferred O} {ds : List (Deferred O)} :
      Rules P ⟨.done, L, st, .scope b dm (d :: ds) :: k⟩ none .silent ⟨.exec (.call none d.f d.args
        d.site), L, st, .resume .fall :: .scope b dm ds :: k⟩
  | doneScope {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {b : BlockId} {dm : List Var}
      {st₁ : O.Store} :
      O.life (.drop ((List.map Prod.fst L).filter (fun x => decide (x ∉ dm)))) st = some st₁ →
      Rules P ⟨.done, L, st, .scope b dm [] :: k⟩ none .silent ⟨.done, (L.filter (fun e => decide (e.1 ∈
        dm))), st₁, k⟩
  | exitCleanup {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {ex : Exit O.Val}
      {b : BlockId} {dm : List Var} {d : Deferred O} {ds : List (Deferred O)} :
      Rules P ⟨.exiting ex, L, st, .scope b dm (d :: ds) :: k⟩ none .silent ⟨.exec (.call none d.f d.args
        d.site), L, st, .resume (.exit ex) :: .scope b dm ds :: k⟩
  | exitScope {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {ex : Exit O.Val} {b : BlockId}
      {dm : List Var} {st₁ : O.Store} :
      O.life (.drop ((List.map Prod.fst L).filter (fun x => decide (x ∉ dm)))) st = some st₁ →
      Rules P ⟨.exiting ex, L, st, .scope b dm [] :: k⟩ none .silent ⟨.exiting ex, (L.filter (fun e =>
        decide (e.1 ∈ dm))), st₁, k⟩
  | exitSeq {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {ex : Exit O.Val} {t : Stmt O} :
      Rules P ⟨.exiting ex, L, st, .seq t :: k⟩ none .silent ⟨.exiting ex, L, st, k⟩
  | exitTest {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {ex : Exit O.Val} {l : LoopId}
      {cr : Stmt O} {test : O.Expr} {body : Stmt O} {site : SiteId} {dm : List Var} {st₁ : O.Store} :
      O.life (.drop ((List.map Prod.fst L).filter (fun x => decide (x ∉ dm)))) st = some st₁ →
      Rules P ⟨.exiting ex, L, st, .test l cr test body site dm :: k⟩ none .silent ⟨.exiting ex,
        (L.filter (fun e => decide (e.1 ∈ dm))), st₁, k⟩
  | testtrue {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} {dm : List Var} {v : O.Val} {st₁ : O.Store}
      {st₂ : O.Store} :
      O.eval L st test = .ok (v, st₁) →
      O.test v = some true →
      O.life (.drop ((List.map Prod.fst L).filter (fun x => decide (x ∉ dm)))) st₁ = some st₂ →
      Rules P ⟨.done, L, st, .test l cr test body site dm :: k⟩ none .silent ⟨.exec body, (L.filter (fun
        e => decide (e.1 ∈ dm))), st₂, .body l cr test body site :: k⟩
  | testfalse {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} {dm : List Var} {v : O.Val} {st₁ : O.Store}
      {st₂ : O.Store} :
      O.eval L st test = .ok (v, st₁) →
      O.test v = some false →
      O.life (.drop ((List.map Prod.fst L).filter (fun x => decide (x ∉ dm)))) st₁ = some st₂ →
      Rules P ⟨.done, L, st, .test l cr test body site dm :: k⟩ none .silent ⟨.done, (L.filter (fun e =>
        decide (e.1 ∈ dm))), st₂, k⟩
  | testTrap {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} {dm : List Var} {kd : TrapKind} :
      O.eval L st test = .trap kd →
      Rules P ⟨.done, L, st, .test l cr test body site dm :: k⟩ none .silent ⟨.trapped kd site, L, st, k⟩
  | doneBody {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} :
      Rules P ⟨.done, L, st, .body l cr test body site :: k⟩ none .silent ⟨.exec (.loop l cr test body
        site), L, st, k⟩
  | resumeFall {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} :
      Rules P ⟨.done, L, st, .resume .fall :: k⟩ none .silent ⟨.done, L, st, k⟩
  | resumeExit {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {ex : Exit O.Val} :
      Rules P ⟨.done, L, st, .resume (.exit ex) :: k⟩ none .silent ⟨.exiting ex, L, st, k⟩
  | endFall {L : AList Var O.Val} {st st' : O.Store} {k : List (Frame O)} :
      O.life .leave st = some st' →
      Rules P ⟨.done, L, st, .functionEnd :: k⟩ none .silent ⟨.done, L, st', k⟩
  | endReturn {L : AList Var O.Val} {st st' : O.Store} {k : List (Frame O)} {v : O.Val} :
      O.life .leave st = some st' →
      Rules P ⟨.exiting (.ret v), L, st, .functionEnd :: k⟩ none .silent
        ⟨.exiting (.ret v), L, st', k⟩
  | implicitReturn {L : AList Var O.Val} {st st' : O.Store} {k : List (Frame O)}
      {dst : Option Var} {caller L' : AList Var O.Val} :
      Destination O dst O.unitVal caller st L' st' →
      Rules P ⟨.done, L, st, .ret dst caller :: k⟩ none .silent ⟨.done, L', st', k⟩
  | explicitReturn {L : AList Var O.Val} {st st' : O.Store} {k : List (Frame O)} {v : O.Val}
      {dst : Option Var} {caller L' : AList Var O.Val} :
      Destination O dst v caller st L' st' →
      Rules P ⟨.exiting (.ret v), L, st, .ret dst caller :: k⟩ none .silent ⟨.done, L', st', k⟩
  | brkHere {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} :
      Rules P ⟨.exiting (.brk l), L, st, .body l cr test body site :: k⟩ none .silent ⟨.done, L, st, k⟩
  | brkOuter {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {l' : LoopId}
      {cr : Stmt O} {test : O.Expr} {body : Stmt O} {site : SiteId} :
      l' ≠ l →
      Rules P ⟨.exiting (.brk l'), L, st, .body l cr test body site :: k⟩ none .silent ⟨.exiting (.brk
        l'), L, st, k⟩
  | contHere {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {cr : Stmt O}
      {test : O.Expr} {body : Stmt O} {site : SiteId} :
      Rules P ⟨.exiting (.cont l), L, st, .body l cr test body site :: k⟩ none .silent ⟨.exec (.loop l cr
        test body site), L, st, k⟩
  | contOuter {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {l : LoopId} {l' : LoopId}
      {cr : Stmt O} {test : O.Expr} {body : Stmt O} {site : SiteId} :
      l' ≠ l →
      Rules P ⟨.exiting (.cont l'), L, st, .body l cr test body site :: k⟩ none .silent ⟨.exiting (.cont
        l'), L, st, k⟩
  | returnBody {L : AList Var O.Val} {st : O.Store} {k : List (Frame O)} {v : O.Val} {l : LoopId}
      {cr : Stmt O} {test : O.Expr} {body : Stmt O} {site : SiteId} :
      Rules P ⟨.exiting (.ret v), L, st, .body l cr test body site :: k⟩ none .silent ⟨.exiting (.ret v),
        L, st, k⟩


/-- Many steps, with the events they emitted in order. -/
inductive Steps (P : Program O) : Config O → List O.Event → Config O → Prop where
  | refl (c : Config O) : Steps P c [] c
  | step {c l c' tr c''} : Step P c l c' → Steps P c' tr c'' → Steps P c (l.events ++ tr) c''

/-- The configuration that runs function `fn` on argument values `vs`, in state `st`, as the whole
program: its `return` ends the run with the returned value (`Final.returned`), and a body that ends
without one ends it normally (`Final.normal`). How either becomes the process's exit is C6. -/
def enter (fn : Fn O) (vs : List O.Val) (st : O.Store) : Option (Config O) :=
  (O.life (.enter (fn.params.map Prod.fst)) st).map fun st' =>
    ⟨.exec fn.body, (fn.params.map Prod.fst).zip vs, st',
      [.scope fn.block (fn.params.map Prod.fst) [], .functionEnd]⟩

/-! ## Cleanup plans

What an exit will run, read from the frames: the frames an exit passes on its way to the frame
that receives it, and the deferred calls of their scopes in the order they run. -/

/-- The frames exit `e` passes through without being received: the rest of a block, a scope, a
loop's condition region, and the body of another loop (or any loop, for a `return`). -/
def Passes (e : Exit O.Val) : Frame O → Prop
  | .seq _ => True
  | .scope .. => True
  | .test .. => True
  | .body l .. => match e with
    | .brk l' => l' ≠ l
    | .cont l' => l' ≠ l
    | .ret _ => True
  | .resume _ => False
  | .functionEnd => False
  | .ret .. => False

/-- The deferred calls frames hold, in the order an exit through them runs them: the innermost
scope first, and within a scope the newest registration first. -/
def plan : List (Frame O) → List (Deferred O)
  | [] => []
  | .scope _ _ ds :: k => ds ++ plan k
  | _ :: k => plan k

/-- The locals left after an exit passes these frames: each scope restores its own. -/
def unwindLocals : List (Frame O) → AList Var O.Val → AList Var O.Val
  | [], L => L
  | .scope _ dm _ :: k, L => unwindLocals k (restrict dm L)
  | .test _ _ _ _ _ dm :: k, L => unwindLocals k (restrict dm L)
  | _ :: k, L => unwindLocals k L

/-- A cleanup call that completes: from locals `L` and state `st`, on any frames, it runs to its
normal end with events `tr` and state `st'`, and gives the locals back unchanged (a call restores
its caller's locals). -/
def Completes (P : Program O) (L : AList Var O.Val) (d : Deferred O) (st : O.Store)
    (tr : List O.Event) (st' : O.Store) : Prop :=
  ∀ k, Steps P ⟨.exec d.stmt, L, st, k⟩ tr ⟨.done, L, st', k⟩

/-- The calls `ds` run one after another from locals `L`, each completing, the state threaded from
each to the next: in list order, with the events of each in turn. -/
inductive RunsAll (P : Program O) (L : AList Var O.Val) :
    List (Deferred O) → O.Store → List O.Event → O.Store → Prop where
  | nil (st : O.Store) : RunsAll P L [] st [] st
  | cons {d ds st tr₁ st₁ tr₂ st₂} : Completes P L d st tr₁ st₁ → RunsAll P L ds st₁ tr₂ st₂ →
      RunsAll P L (d :: ds) st (tr₁ ++ tr₂) st₂

/-- The successful cleanup an exit through frames `pre` performs, from locals `L` and state `st`: each scope's
calls run in turn (`RunsAll`), with the locals that scope restores passed on to the next, the
innermost scope first. The calls it runs are exactly `plan pre`, in that order
(certificate helper `cleans_iff_runs_plan_inv`, `planWith_calls`). -/
inductive Cleans (P : Program O) :
    List (Frame O) → AList Var O.Val → O.Store → List O.Event → O.Store → Prop where
  | nil (L : AList Var O.Val) (st : O.Store) : Cleans P [] L st [] st
  | scope {b dm ds pre L st tr₁ st₁ stDrop tr₂ st₂} : RunsAll P L ds st tr₁ st₁ →
      dropOut O dm L st₁ = some stDrop →
      Cleans P pre (restrict dm L) stDrop tr₂ st₂ →
      Cleans P (.scope b dm ds :: pre) L st (tr₁ ++ tr₂) st₂
  | seq {t pre L st tr st'} : Cleans P pre L st tr st' → Cleans P (.seq t :: pre) L st tr st'
  | test {l cr t b site dm pre L st stDrop tr st'} : dropOut O dm L st = some stDrop →
      Cleans P pre (restrict dm L) stDrop tr st' →
      Cleans P (.test l cr t b site dm :: pre) L st tr st'
  | body {l cr t b site pre L st tr st'} : Cleans P pre L st tr st' →
      Cleans P (.body l cr t b site :: pre) L st tr st'

/-! ## Destruction and receivers -/

/-- Whether function `f` in `P` is a valid `Destroy` implementation for type `T` (OD60, Q2.7,
Q2.8, owner decision 2026-11-08 item 7): `T` is not `Copy`, and `f` takes a single ordinary
parameter of type `T` and returns `Unit`. -/
def validDestroyFn [DecidableEq O.Ty] (P : Program O) (T : O.Ty) (f : FnId) : Bool :=
  !O.isCopy T && match AList.lookup P.fns f with
    | some fn => match fn.params with
      | [(_, paramTy)] => decide (paramTy = T) && decide (fn.result = O.unitTy)
      | _ => false
    | none => false

/-- The cleanup call that destroys a value of type `T`, given by the operand that moves it, when
the candidate table `impl` assigns `T` a valid `Destroy` implementation in `P`. -/
def checkedDestroyCall [DecidableEq O.Ty] (P : Program O) (impl : O.Ty → Option FnId) (T : O.Ty)
    (arg : O.Expr) (site : SiteId) : Option (Deferred O) :=
  (impl T).bind fun f => if validDestroyFn P T f then some ⟨f, [arg], site⟩ else none

/-- The one consuming destruction protocol (OD60, Q2.7, owner decision 2026-11-08 item 7). For each
type with `Destroy`, `impl` names the function that destroys it. That function's only parameter
is an ordinary parameter of that type, taken by value (it consumes the value), and it returns
`Unit`; there is no receiver form. `Copy` and `Destroy` are disjoint (Q2.8). A scope destroys a
value only through a call it registered (`destroyCall`): no destructor runs implicitly. -/
structure DestroyProtocol (P : Program O) where
  impl : O.Ty → Option FnId
  sig : ∀ T f, impl T = some f →
    ∃ fn x, AList.lookup P.fns f = some fn ∧ fn.params = [(x, T)] ∧ fn.result = O.unitTy
  notCopy : ∀ T f, impl T = some f → O.isCopy T = false

/-- The cleanup call that destroys a value of type `T`, given by the operand that moves it. -/
def DestroyProtocol.destroyCall {P : Program O} (D : DestroyProtocol P) (T : O.Ty)
    (arg : O.Expr) (site : SiteId) : Option (Deferred O) :=
  (D.impl T).map fun f => ⟨f, [arg], site⟩

/-! ## Destruction order (Q2.3, Q3.8)

The order in which the container `Destroy` implementations visit the parts of a value. They are
ordinary checked functions (Q2.7); these schedules are what their bodies must follow, stated once
here so every implementation and its proof refer to the same order. A zero-sized element is
visited in its index position like any other (Q3.8): the schedules do not look at sizes. -/

/-- A part of a value that destruction visits. -/
inductive Part where
  /-- Element `i` of a sequence. -/
  | elem (i : Nat)
  /-- The key, or the value, of the entry with the `i`-th smallest key of an ordered map. -/
  | key (i : Nat)
  | value (i : Nat)
  /-- The payload of a heap cell, an `Option` or a `Result`. -/
  | payload
  /-- A sequence's backing storage, a heap cell, or a map's nodes: released last. -/
  | storage
  deriving DecidableEq, Repr

/-- A sequence of `n` elements: indices `0 … n−1` in increasing order, then the backing (Q2.3). -/
def seqDestroyOrder (n : Nat) : List Part := (List.range n).map .elem ++ [.storage]

/-- An ordered map of `n` entries: ascending key order, each key before its value, then the nodes
(Q2.3). -/
def mapDestroyOrder (n : Nat) : List Part :=
  (List.range n).flatMap (fun i => [.key i, .value i]) ++ [.storage]

/-- A heap cell: its payload, then the cell. -/
def heapDestroyOrder : List Part := [.payload, .storage]

/-- An `Option` or `Result`: the payload that is present, if any. -/
def payloadDestroyOrder (present : Bool) : List Part := if present then [.payload] else []

/-! ## Running

`run` drives the step function with an oracle for the environment's answers, for at most `fuel`
steps. It is the skeleton of the reference evaluator (Q9.9, C8): an answer outside the operation's
contract is refused, never taken, and running out of fuel is reported as such, never as a result
of the program. -/

/-- The answer to a request: given the events so far (oldest first), the operation, its arguments,
its site and the current state. -/
abbrev Oracle (O : Operands) :=
  List O.Event → O.Prim → List O.Val → SiteId → O.Store → Option (Answer O.Val O.Event O.Store)

/-- How a run of `run` ended. The report retains its classification separately
from the complete residual configuration, whose store is the final shared state. -/
inductive Ending (O : Operands) where
  /-- The program finished; see `Report.residual` for its complete final state. -/
  | final (f : Final O.Val)
  /-- No rule applies: unsafe stuckness. -/
  | stuck
  /-- The oracle gave no answer: the run waits on the environment. C8 refines this (a run that
  blocks forever keeps this classification), and C6 splits a request from its response. -/
  | noAnswer
  /-- The oracle gave an answer outside the operation's contract: refused, never taken. -/
  | badAnswer
  /-- The fuel ran out: a statement about the budget only. -/
  | outOfFuel

/-- A run's events, in order, and how it ended. -/
structure Report (O : Operands) where
  events : List O.Event
  ending : Ending O
  /-- Exact configuration at the stopping boundary, also for final runs. -/
  residual : Config O
  /-- Unused transition budget. Only an accepted transition spends fuel. -/
  fuel : Nat

/-- Run for at most `fuel` steps; `hist` are the events so far. A final configuration is reported
as final whatever fuel is left, so a run that ends on its last unit of fuel is not "out of fuel".
The optional evaluator is passed to the sole dispatcher at every recursive transition. -/
def runFrom (P : Program O) (ρ : Oracle O) (fuel : Nat) (hist : List O.Event) (c : Config O)
    (evaluate : AList Var O.Val → O.Store → O.Expr → Res (O.Val × O.Store) := O.eval) : Report O :=
  match c.ctrl, c.final?, fuel with
  | .refused, _, _ => ⟨hist, .stuck, c, fuel⟩
  | _, some f, _ => ⟨hist, .final f, c, fuel⟩
  | _, none, 0 => ⟨hist, .outOfFuel, c, 0⟩
  | _, none, n + 1 =>
    match step P c evaluate with
    | none => ⟨hist, .stuck, c, n + 1⟩
    | some (.next c') => runFrom P ρ n hist c' evaluate
    | some (.request p vs site st k) =>
      match ρ hist p vs site st with
      | none => ⟨hist, .noAnswer, c, n + 1⟩
      | some a =>
        if O.allows p vs st a then
          match k a with
          | some c' => runFrom P ρ n (hist ++ a.event.toList) c' evaluate
          | none => ⟨hist, .stuck, c, n + 1⟩
        else ⟨hist, .badAnswer, c, n + 1⟩

/-- Run from `c` with no events yet. -/
def run (P : Program O) (ρ : Oracle O) (fuel : Nat) (c : Config O)
    (evaluate : AList Var O.Val → O.Store → O.Expr → Res (O.Val × O.Store) := O.eval) : Report O :=
  runFrom P ρ fuel [] c evaluate

/-- Enter and run using the sole driver. `none` means argument-count mismatch,
not lifecycle refusal. Refused entry returns the same unsafe-stuck classification as
mid-run refusal, with the original store, proposed parameter locals and scope, and
all fuel unused. The `refused` control makes this residual impossible to resume.
This reporting convention is an interface choice, not an additional owner decision. -/
def runFn (P : Program O) (ρ : Oracle O) (fuel : Nat) (fn : Fn O) (vs : List O.Val)
    (st : O.Store) : Option (Report O) :=
  if fn.params.length = vs.length then
    let c := (enter fn vs st).getD
      ⟨.refused, (fn.params.map Prod.fst).zip vs, st,
        [.scope fn.block (fn.params.map Prod.fst) [], .functionEnd]⟩
    some (run P ρ fuel c)
  else none

end ConcreteSpec.Core.Exec

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Answer.label.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Config.final?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Config.final?._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Config.final?._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Deferred.stmt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.DestroyProtocol.destroyCall.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Label.events.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.Passes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.bindDst.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.bindLife.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.checkedDestroyCall.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.dead.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.dom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.dropOut.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.enter.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.evalArgs.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.evalArgs.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.onRes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.plan.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.plan.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.plan._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.register.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.register.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.register._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.register._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.restrict.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.run.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.runFn.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.runFrom.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.runFrom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.runFrom._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.seqDestroyOrder.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.startCleanup.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.step.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.step.match_1.congr_eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.stepExit.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.stepExit.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.unwindLocals.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.unwindLocals.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.unwindLocals._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.validDestroyFn.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.Exec.validDestroyFn.congr_simp
