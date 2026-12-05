import Concrete.Memory.SSARenamingSim.EdgeParameters
import Concrete.Memory.DefinitelyBound
import Concrete.Memory.SSARenamingSim.Destructure

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA

variable {slice : Slice} {profile : Profile}

abbrev PayloadState (slice : Slice) (profile : Profile) := MemoryRegisters (sliceLanguage slice) profile

/-- Integer storage retains the width of its declaration. Physical byte
loads recover their width from the codec instead of the frame tables. -/
def IntegerPayload (ty : EarlyTy) (value : EarlyValue) : Prop :=
  ∀ t, ty = .scalar (.int t) → ∃ n, value = .scalar (.int t n)

def IntegerTable (source : EarlyMem slice profile) (fn : FnId) (table : AList PlaceId EarlyValue) : Prop :=
  ∀ root value, AList.lookup table root = some value → ∀ t,
    source.rootType (language := sliceLanguage slice) fn root = some (.scalar (.int t)) →
    IntegerPayload (.scalar (.int t)) value

def IntegerFrame (source : EarlyMem slice profile)
    (frame : MemoryFrame EarlyValue) : Prop :=
  IntegerTable source frame.frame frame.virtualValues ∧ IntegerTable source frame.frame frame.zeroValues ∧ frame.addressIds = []

def IntegerState (source : EarlyMem slice profile) (state : PayloadState slice profile) : Prop :=
  IntegerFrame source state.toMemoryFrame ∧ ∀ saved ∈ state.callers, IntegerFrame source saved.caller

private theorem checkedPlaceRoot {source : EarlyMem slice profile} {q : PayloadState slice profile}
    {ty} {place : MemoryPlace EarlyTy ty}
    (valid : source.validPlace q place = true) :
    source.rootType (language := sliceLanguage slice) q.frame place.logical.root = some ty ∧ place.logical.path = [] := by
  letI := (sliceLanguage slice).typeDecidableEq
  have part := (of_decide_eq_true valid).2
  obtain ⟨rt, declared, checked⟩ := Option.bind_eq_some_iff.mp part
  cases h : place.logical.path with
  | nil =>
    rw [h] at checked
    change some rt = some ty at checked
    exact ⟨declared.trans checked, rfl⟩
  | cons field rest =>
    change place.logical.path.foldlM (sliceLanguage slice).fieldType rt = some ty at checked
    rw [h] at checked
    cases checked

private theorem IntegerTable.erase {source : EarlyMem slice profile} {fn table root}
    (typed : IntegerTable source fn table) :
    IntegerTable source fn (AList.erase table root) := by
  intro key value found t declared
  by_cases same : key = root
  · subst key
    rw [AList.lookup_erase, ite_eq_left rfl] at found
    cases found
  · rw [AList.lookup_erase, ite_eq_right same] at found
    exact typed key value found t declared

private theorem IntegerTable.insert {source : EarlyMem slice profile} {fn table root ty value}
    (typed : IntegerTable source fn table)
    (declared : source.rootType (language := sliceLanguage slice) fn root = some ty)
    (payload : IntegerPayload ty value) :
    IntegerTable source fn ((root, value) :: AList.erase table root) := by
  intro key v found t ht
  by_cases same : key = root
  · subst key
    rw [AList.lookup_cons, ite_eq_left rfl] at found
    cases Option.some.inj found
    exact Option.some.inj (declared.symm.trans ht) ▸ payload
  · rw [AList.lookup_cons, ite_eq_right (Ne.symm same)] at found
    exact typed.erase key v found t ht

private theorem IntegerFrame.load {source : EarlyMem slice profile}
    {p : PayloadState slice profile} {ty} {place : MemoryPlace EarlyTy ty} {value}
    (typed : IntegerFrame source p.toMemoryFrame) (loaded : source.loadValue p place = some value) :
    IntegerPayload ty value := by
  intro t tyEq
  subst ty
  unfold Memory.loadValue at loaded
  split at loaded
  case isFalse => cases loaded
  case isTrue =>
    unfold Memory.loadBacking at loaded
    simp only [bind, Option.bind] at loaded
    split at loaded
    case isTrue => cases loaded
    case isFalse valid =>
      have valid' : source.validPlace p place = true := by simpa using valid
      obtain ⟨declared, path⟩ := checkedPlaceRoot valid'
      split at loaded
      case isTrue => cases loaded
      case isFalse =>
        split at loaded
        case h_1 =>
          have entry : AList.lookup p.virtualValues place.logical.root = some value := by
            cases h : AList.lookup p.virtualValues place.logical.root with
            | none => simp [h, path] at loaded
            | some v => simpa [h, path] using loaded
          exact typed.1 place.logical.root value entry t declared t rfl
        case h_2 =>
          split at loaded
          case isTrue =>
            have entry : AList.lookup p.zeroValues place.logical.root = some value := by
              cases h : AList.lookup p.zeroValues place.logical.root with
              | none => simp [h, path] at loaded
              | some v => simpa [h, path] using loaded
            exact typed.2.1 place.logical.root value entry t declared t rfl
          case isFalse =>
            unfold Memory.loadMaterialized at loaded
            obtain ⟨bytes, _, decode⟩ := Option.bind_eq_some_iff.mp loaded
            have intTy : (sliceLanguage slice).scalarType (.scalar (.int t)) = some (.int t) := rfl
            rw [intTy] at decode
            obtain ⟨decoded, read, eq⟩ := Option.bind_eq_some_iff.mp decode
            have valueEq : some (.scalar decoded) = some value := eq
            cases Option.some.inj valueEq
            obtain ⟨n, _, rfl⟩ := Option.map_eq_some_iff.mp read
            exact ⟨n, rfl⟩

private theorem IntegerState.read {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {ty} {operand : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty} {value}
    (typed : IntegerState source p) (executed : source.readValue p operand = some (value, q)) :
    IntegerPayload ty value ∧ IntegerState source q := by
  cases operand with
  | literal lit =>
    obtain ⟨decoded, read, eq⟩ := Option.map_eq_some_iff.mp ((Memory.readLiteral_eq ..).symm.trans executed)
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
    refine ⟨?_, typed⟩
    intro t same
    subst ty
    change (if lit.encoding.length = t.byteSize then some (.scalar (.int t _)) else none) = some decoded at read
    split at read
    · exact ⟨_, (Option.some.inj read).symm⟩
    · cases read
  | copy place =>
    obtain ⟨_, _, loaded, rfl⟩ := (Memory.copyRead_iff ..).mp executed
    exact ⟨typed.1.load loaded, typed⟩
  | move place =>
    simp only [Memory.readValue] at executed
    obtain ⟨_, _, rest⟩ := Option.bind_eq_some_iff.mp executed
    obtain ⟨_, loaded, finish⟩ := Option.bind_eq_some_iff.mp rest
    split at finish
    · obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj finish)
      exact ⟨typed.1.load loaded, typed⟩
    · obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj finish)
      exact ⟨typed.1.load loaded, ⟨⟨typed.1.1.erase, typed.1.2.1.erase, typed.1.2.2⟩, typed.2⟩⟩

private theorem IntegerState.begin {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {root}
    (typed : IntegerState source p) (step : source.Begins p root q) : IntegerState source q := by
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := step
  all_goals exact typed

private theorem IntegerState.release {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {root}
    (typed : IntegerState source p) (step : source.Ends p root q) : IntegerState source q := by
  obtain ⟨_, ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := step
  all_goals exact ⟨⟨typed.1.1.erase, typed.1.2.1.erase, by simp [typed.1.2.2, AList.erase]⟩, typed.2⟩

private theorem IntegerState.write {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {ty value} {place : MemoryPlace EarlyTy ty}
    (typed : IntegerState source p) (payload : IntegerPayload ty value)
    (step : source.Writes p place value q) : IntegerState source q := by
  obtain ⟨declared, whole⟩ := checkedPlaceRoot step.1.1
  have run := step.2.2.1
  simp only [Memory.writeValue] at run
  split at run
  · cases run
  obtain ⟨owners, _, saved⟩ := Option.bind_eq_some_iff.mp run
  cases place with
  | mk logical storage =>
    cases storage <;> dsimp only at saved
    case virtual =>
      obtain ⟨table, update, eq⟩ := Option.bind_eq_some_iff.mp saved
      cases Option.some.inj eq
      have tableAt : table = (logical.root, value) :: AList.erase p.virtualValues logical.root := by
        unfold Memory.replaceLocal at update
        have initial : logical.path = [] := whole
        with_unfolding_all rw [initial] at update
        exact (Option.some.inj update).symm
      subst table
      exact ⟨⟨typed.1.1.insert declared payload, typed.1.2⟩, typed.2⟩
    case materialized =>
      split at saved
      · obtain ⟨table, update, eq⟩ := Option.bind_eq_some_iff.mp saved
        cases Option.some.inj eq
        have tableAt : table = (logical.root, value) :: AList.erase p.zeroValues logical.root := by
          unfold Memory.replaceLocal at update
          have initial : logical.path = [] := whole
          with_unfolding_all rw [initial] at update
          exact (Option.some.inj update).symm
        subst table
        exact ⟨⟨typed.1.1, typed.1.2.1.insert declared payload, typed.1.2.2⟩, typed.2⟩
      · obtain ⟨_, _, runs⟩ := Option.bind_eq_some_iff.mp saved
        obtain ⟨_, _, stores⟩ := Option.bind_eq_some_iff.mp runs
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp stores
        cases Option.some.inj eq
        exact typed

inductive IntegerPayloads : List EarlyTy → List EarlyValue → Prop
  | nil : IntegerPayloads [] []
  | cons {ty value types values} : IntegerPayload ty value → IntegerPayloads types values →
      IntegerPayloads (ty :: types) (value :: values)

private theorem IntegerState.operands {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {args values}
    (typed : IntegerState source p) (evaluated : source.readOperands args p = some (values, q)) :
    IntegerPayloads (args.map Sigma.fst) values ∧ IntegerState source q := by
  induction args generalizing p q values with
  | nil =>
    cases Option.some.inj evaluated
    exact ⟨.nil, typed⟩
  | cons operand operands ih =>
    obtain ⟨⟨v, read⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨vs, done⟩, rest, eq⟩ := Option.bind_eq_some_iff.mp pending
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj eq)
    obtain ⟨head, current⟩ := typed.read first
    obtain ⟨tail, final⟩ := ih current rest
    exact ⟨.cons head tail, final⟩

private theorem IntegerState.params {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {dests values}
    (typed : IntegerState source p)
    (payloads : IntegerPayloads (dests.map Sigma.fst) values)
    (step : source.WriteParams dests values p q false) : IntegerState source q := by
  induction dests generalizing p q values with
  | nil =>
    cases step
    exact typed
  | cons dst dests ih =>
    cases values with
    | nil => cases step
    | cons value values =>
      obtain ⟨opened, saved, start, write, tail⟩ := normalParameterCons step
      have atWrite : IntegerState source opened := by
        split at start
        · subst start
          exact typed
        · exact typed.begin start
      cases payloads with
      | cons head rest => exact ih (atWrite.write head write) rest tail

private theorem operationInteger {slice : Slice}
    {env op inputs ty values target addresses before result effects after}
    (run : (sliceLanguage slice).operation env op inputs ty values target addresses before result effects after) :
    IntegerPayload ty result := by
  intro t type
  subst ty
  have computed := run.2.1
  clear run
  -- Expose the sealed evaluator by definitional equality before inverting the result.
  let evaluate (op : Operator) (inputs : List EarlyTy) (ty : EarlyTy) (values : List EarlyValue) : Res EarlyValue :=
    match op, inputs, ty, values with
    | .named ⟨"destructureEmpty"⟩, [.nominal id], .scalar .unit, [.other actual] =>
      if actual = id && env.emptyLinear id then Res.ok (.scalar .unit) else .stuck
    | .named ⟨"constructEmpty"⟩, [], .nominal id, [] =>
      if env.emptyLinear id then .ok (.other id) else .stuck
    | .read, [.nominal src], .nominal dst, [.other value] =>
      if src = dst && value = dst && env.emptyLinear dst then .ok (.other value) else .stuck
    | .read, [.scalar input], .scalar output, [.scalar value] =>
      if input = output ∧ value.ty = output then .ok (.scalar value) else .stuck
    | .arithmetic (.plain .add), [.scalar (.int left), .scalar (.int right)],
        .scalar (.int output), [.scalar (.int lt l), .scalar (.int rt r)] =>
      if left = output ∧ right = output ∧ lt = output ∧ rt = output then
        (plain output .add l r).map (CoreValue.scalar ∘ CVal.int output)
      else .stuck
    | _, _, _, _ => .stuck
  change evaluate op inputs (.scalar (.int t)) values = .ok result at computed
  dsimp only [evaluate] at computed
  split at computed
  case h_1 => rename_i impossible; cases impossible
  case h_2 => rename_i impossible; cases impossible
  case h_3 => rename_i impossible; cases impossible
  case h_4 =>
    rename_i input output value matched
    cases matched
    split at computed
    · rename_i typed
      cases computed
      have valueType := typed.2
      cases value <;> cases valueType
      exact ⟨_, rfl⟩
    · cases computed
  case h_5 =>
    rename_i left right output lt l rt r matched
    cases matched
    split at computed
    · cases evaluated : plain t .add l r <;> rw [evaluated] at computed <;> cases computed
      exact ⟨_, rfl⟩
    · cases computed
  case h_6 => cases computed

private theorem IntegerState.transfer {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {edge}
    (typed : IntegerState source p) (step : source.Transfer edge p q false) :
    IntegerState source q := by
  obtain ⟨vals, read, block, evaluated, _, types, batch⟩ := step
  have next := typed.operands evaluated
  have arrived : IntegerState source (atPoint read edge.target 0) := next.2
  exact IntegerState.params arrived (types ▸ next.1) batch

private theorem IntegerState.control {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {ending}
    (typed : IntegerState source p) (step : source.ControlStep p q ending false) :
    IntegerState source q := by
  cases ending with
  | jump edge => exact typed.transfer step
  | branch test yes no =>
    obtain ⟨_, _, _, read, _, transfer⟩ := step
    exact (typed.read read).2.transfer transfer
  | ret operand =>
    obtain ⟨caller, tail, values, read, ended, callers, evaluated, _, types, batch⟩ := step
    have result := typed.operands evaluated
    have saved : IntegerFrame source caller.caller := typed.2 caller (callers.symm ▸ .head _)
    have intact : ∀ item ∈ tail, IntegerFrame source item.caller :=
      fun item member => typed.2 item (callers.symm ▸ .tail _ member)
    exact IntegerState.params ⟨saved, intact⟩ (types ▸ result.1) batch
  | trap | invalid => exact step.elim

private theorem IntegerState.instruction {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {inst}
    (typed : IntegerState source p) (step : source.InstructionStep p q false inst false) :
    IntegerState source q := by
  cases inst with
  | bind dst src | assign dst src =>
    obtain ⟨_, _, _, read, written, rfl⟩ := step
    have value := typed.read read
    have stored := value.2.write value.1 written
    exact stored
  | op dst op args checks addresses =>
    obtain ⟨values, read, operands, result, effects, changed, recorded, evaluated, _, resolved, ran, _, wrote, rfl⟩ := step
    have payload := operationInteger ran
    obtain ⟨nil, _, rfl, rfl⟩ := ran
    have empty := mapM_nil_of_result_nil (nil ▸ resolved)
    subst addresses
    have decoded := typed.operands ((readArgs_eq_readOperands args p).symm.trans evaluated)
    have noAddresses := Memory.operationStore_addressed_nil (logical := false) decoded.2.1.2.2
      (fun caller member => (decoded.2.2 caller member).2.2)
    change source.Writes (Memory.applyOperation read false (Memory.operationStore read false)) dst result recorded at wrote
    rw [Memory.applyOperation_id noAddresses] at wrote
    have stored := decoded.2.write payload wrote
    exact stored
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, _, x, y, _, readLeft, readRight, _, _, ⟨_, sum, overflow⟩, rfl⟩ := step
    have afterRead := ((typed.read readLeft).2.read readRight).2
    have int : IntegerPayload (.scalar (.int t)) (.scalar (.int t (wrapping t .add x y))) := by
      intro width eq
      cases eq
      exact ⟨_, rfl⟩
    have bool : IntegerPayload (.scalar .bool) (.scalar (.bool (decide (checked t .add x y = .error .overflow)))) :=
      fun _ impossible => by cases impossible
    have stored := (afterRead.write int sum).write bool overflow
    exact stored
  | beginLifetime root =>
    obtain ⟨_, step, rfl⟩ := step
    have started := typed.begin step
    exact started
  | endLifetime root =>
    obtain ⟨_, step, rfl⟩ := step
    have ended := typed.release step
    exact ended
  | destructure src fields =>
    have empty := Classical.byContradiction (fun nonempty => slice_destructure_no_step nonempty step)
    subst fields
    obtain ⟨_, _, _, _, read, _, projected, batch, rfl⟩ := step
    change some [] = _ at projected
    cases Option.some.inj projected
    have equal := Memory.ParamOutcome.empty batch
    exact equal.1.symm ▸ (typed.read read).2
  | call callee dst args checks =>
    obtain ⟨_, values, read, graph, entry, evaluated, _, _, types, batch⟩ := step
    have ready := typed.operands evaluated
    have initial : IntegerFrame source
        (⟨callee, graph.entry, 0, [], [], [], [], [], [], []⟩ : MemoryFrame EarlyValue) :=
      ⟨(fun _ _ impossible => by cases impossible), (fun _ _ impossible => by cases impossible), rfl⟩
    have saved : ∀ item ∈ (⟨read.advance.toMemoryFrame, dst⟩ :: read.callers),
        IntegerFrame source item.caller := by
      intro item member
      rcases List.mem_cons.mp member with rfl | prior
      · exact ready.2.1
      · exact ready.2.2 item prior
    exact IntegerState.params ⟨initial, saved⟩ (types ▸ ready.1) batch

private theorem IntegerState.step {source : EarlyMem slice profile}
    {p q : PayloadState slice profile}
    (typed : IntegerState source p) (step : source.Step p q) : IntegerState source q := by
  unfold Memory.Step at step
  split at step
  · contradiction
  split at step
  · obtain ⟨rfl, _⟩ := step
    exact typed
  · obtain ⟨block, _, fetch⟩ := step
    split at fetch
    · exact typed.instruction fetch
    · exact typed.control fetch.2

theorem IntegerState.reached {source : EarlyMem slice profile}
    {p : PayloadState slice profile}
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    IntegerState source p := by
  apply Concrete.Memory.finite_invariant (Memory.Execution (language := sliceLanguage slice)) source
    (IntegerState source) _ _ reached
  · intro q initial
    cases Memory.execution_initial_iff.mp initial
    exact ⟨⟨(fun _ _ impossible => by cases impossible), (fun _ _ impossible => by cases impossible), rfl⟩,
      fun _ impossible => by cases impossible⟩
  · intro q next typed tick
    exact typed.step (Memory.execution_step_iff.mp tick)

theorem IntegerState.residualOperands {source : EarlyMem slice profile}
    {p q : PayloadState slice profile} {t}
    {l r : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {values}
    (typed : IntegerState source p) (read : source.readOperands [⟨_, l⟩, ⟨_, r⟩] p = some (values, q)) :
    ∃ x y : Int, values = [.scalar (.int t x), .scalar (.int t y)] := by
  obtain ⟨payloads, _⟩ := typed.operands read
  cases payloads with
  | cons lv tail =>
    cases tail with
    | cons rv tail =>
      cases tail
      obtain ⟨x, rfl⟩ := lv t rfl
      obtain ⟨y, rfl⟩ := rv t rfl
      exact ⟨x, y, rfl⟩

end Concrete.Memory.SSARenaming
