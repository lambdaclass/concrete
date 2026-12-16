import Concrete.Backend.LCBComplete.Form
import Concrete.Backend.LCBComplete.Normal

/-!
# The emitter's body for a slice-0 program is a `Body`

`body_of_tree`: values are numbered in block order, and each operand is read in the block that
defines it or on the one edge into the next. A block's operations are followed in order, with the
registers defined so far and the value each is numbered to (`Numbered`).
-/

namespace Concrete.Backend.LCBComplete

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.Slice0Shape Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Core.LowerMIR (byteTy)
open Concrete.Backend.EmitLCB Concrete.Backend.Runtime Concrete.Backend.LCBWordLemmas
open Concrete.Backend.ValidateEmit (mapM_except_getElem? mem_indexed_getElem? getElem?_indexed_mem indexed_length)
open Concrete.Backend.ValidateEmit.FinalLCB (emitBlock_ok_inv edgesTo_fst)
open LeanCompilerBackend.Verified

variable {slice : Slice}

/-- The registers of `regs` are numbered to the first `count` values from `base`. -/
def Numbered (ids : Nat → Option Nat) (base count : Nat) (regs : Regs) : Prop :=
  ∀ r ∈ regs, ∃ v, ids r.1 = some (base + v) ∧ v < count

private theorem Numbered.mono {ids : Nat → Option Nat} {base count more : Nat} {regs : Regs}
    (ok : Numbered ids base count regs) (le : count ≤ more) : Numbered ids base more regs := fun r m =>
  let ⟨v, found, lt⟩ := ok r m; ⟨v, found, Nat.lt_of_lt_of_le lt le⟩

private theorem bind_ok {ε α β : Type} {x : Except ε α} {k : α → Except ε β} {b : β} (ran : (x >>= k) = .ok b) :
    ∃ a, x = .ok a ∧ k a = .ok b := by
  cases x with
  | error => cases ran
  | ok a => exact ⟨a, rfl, ran⟩

private theorem literal_width {ty : (sliceLanguage slice).operands.Ty} {literal : Literal (sliceLanguage slice).operands.Ty ty}
    {value : Source.Value} (decoded : decodeLiteralWord (sliceLanguage slice) literal = some value) :
    value.width = .word := by
  obtain ⟨v, -, rfl⟩ := Option.map_eq_some_iff.mp decoded
  split <;> first | rfl | exact boolWord_width _

private theorem read_ok {ids : Nat → Option Nat} {base count : Nat} {regs : Regs} {ty : EarlyTy}
    {read : SSARead EarlyTy (EarlyLowering slice).literal ty} {operand : Source.Operand}
    (numbered : Numbered ids base count regs) (inScope : ∀ v, read = .value v → ∃ ty, (v.id, ty) ∈ regs)
    (ran : emitReadWith (sliceLanguage slice) (lang := EarlyLowering slice) ids read = .ok operand) :
    Reads base (base + count) operand := by
  cases read with
  | value v =>
    obtain ⟨ty, m⟩ := inScope v rfl
    obtain ⟨i, found, lt⟩ := numbered _ m
    simp only [emitReadWith, found] at ran
    cases ran
    exact ⟨Nat.le_add_right .., Nat.add_lt_add_left lt base⟩
  | literal l =>
    simp only [emitReadWith] at ran
    split at ran
    · rename_i found
      cases ran
      exact literal_width found
    · cases ran

private theorem in_scope {regs : Regs} {read : SSARead EarlyTy (EarlyLowering slice).literal byteTy}
    (ok : ReadOk regs read) : ∀ v, read = .value v → ∃ ty, (v.id, ty) ∈ regs := by
  rintro v rfl; exact ⟨_, ok⟩

/-- `insts` define the values from `base + from'`, each reading values from `base`. -/
def InstsOk (base from' : Nat) (insts : List Source.Instruction) : Prop :=
  ∀ (i : Nat) inst, insts[i]? = some inst →
    inst.destination = base + from' + i ∧ inst.width = .word ∧ OperationOk base (base + from' + i) inst.operation

private theorem InstsOk.append {base from' : Nat} {first rest : List Source.Instruction}
    (head : InstsOk base from' first) (tail : InstsOk base (from' + first.length) rest) :
    InstsOk base from' (first ++ rest) := by
  intro i inst at'
  by_cases early : i < first.length
  · exact head i inst (by rwa [List.getElem?_append_left early] at at')
  · rw [List.getElem?_append_right (Nat.le_of_not_lt early)] at at'
    have := tail _ inst at'
    rwa [show base + (from' + first.length) + (i - first.length) = base + from' + i by omega] at this

private theorem wrap_ok {base from' : Nat} {left right : Source.Operand}
    (l : Reads base (base + from') left) (r : Reads base (base + from') right) :
    InstsOk base from' (wrapExpansion .add .u8 (base + from') left right) := by
  intro i inst at'
  match i with
  | 0 => cases at'; exact ⟨rfl, rfl, rfl, l, r⟩
  | 1 | 2 | 3 =>
    cases at'
    exact ⟨rfl, rfl, rfl, ⟨by first | exact Nat.le_add_right .. | (change base ≤ base + from' + _; omega), Nat.lt_succ_self _⟩, rfl⟩
  | i + 4 => cases at'

private theorem checked_ok {base from' : Nat} {left right : Source.Operand}
    (l : Reads base (base + from') left) (r : Reads base (base + from') right) :
    InstsOk base from' (checkedOpExpansion .add .u8 (base + from') left right) := by
  refine (wrap_ok l r).append fun i inst at' => ?_
  change _ = some inst at at'
  match i with
  | 0 | 1 =>
    cases at'
    exact ⟨rfl, rfl, rfl, ⟨by change base ≤ base + from' + _; omega,
      by change base + from' + _ < base + (from' + 4) + _; omega⟩, rfl⟩
  | i + 2 => cases at'

/-- The operations of a body, emitted in order from `position n`. -/
private theorem body_ok {norm : NormGraph (EarlyLowering slice)} {base : Nat} {position : Nat → Nat} {regs out : Regs}
    {body : Register.Body slice} (ok : BodyOk regs body out) : ∀ {n : Nat} {groups : List (List Source.Instruction)},
      (∀ i op, body[i]? = some op → position (n + i + 1) = position (n + i) + instWidth op) →
      (∀ i op, body[i]? = some op → ∀ r off, (r, off) ∈ instDefs op →
        regId norm r = some (base + position (n + i) + off)) →
      Numbered (regId norm) base (position n) regs →
      (indexedFrom n body).mapM (fun p => emitInst (sliceLanguage slice) norm (base + position p.1) p.2) = .ok groups →
      InstsOk base (position n) groups.flatten ∧ position n + groups.flatten.length = position (n + body.length) ∧
        Numbered (regId norm) base (position (n + body.length)) out := by
  have step {op : SSAOp (EarlyLowering slice)} {rest : Register.Body slice} {n : Nat} {groups : List (List Source.Instruction)}
      (ran : (indexedFrom n (op :: rest)).mapM
        (fun p => emitInst (sliceLanguage slice) norm (base + position p.1) p.2) = .ok groups) :
      ∃ group more, emitInst (sliceLanguage slice) norm (base + position n) op = .ok group ∧
        (indexedFrom (n + 1) rest).mapM (fun p => emitInst (sliceLanguage slice) norm (base + position p.1) p.2) = .ok more ∧
        groups = group :: more := by
    rw [indexedFrom, List.mapM_cons] at ran
    obtain ⟨group, head, ran⟩ := bind_ok ran
    obtain ⟨more, tail, ran⟩ := bind_ok ran
    exact ⟨group, more, head, tail, (Except.ok.inj ran).symm⟩
  induction ok with
  | nil =>
    intro n groups _ _ numbered ran
    cases ran
    exact ⟨nofun, rfl, numbered⟩
  | @add regs rest out o r left right readsL readsR _ ih =>
    intro n groups steps defs numbered ran
    obtain ⟨group, more, head, tail, rfl⟩ := step ran
    obtain ⟨l', ranL, head⟩ := bind_ok (show (emitRead (sliceLanguage slice) norm left >>= fun l =>
      emitRead (sliceLanguage slice) norm right >>= fun r => pure (wrapExpansion .add .u8 (base + position n) l r)) =
        .ok group from head)
    obtain ⟨r', ranR, head⟩ := bind_ok head
    cases head
    have next : position (n + 1) = position n + 4 := steps 0 _ rfl
    have here := defs 0 _ rfl r 3 (.head _)
    obtain ⟨insts, size, done⟩ := ih (n := n + 1)
      (fun i op at' => by rw [Nat.add_assoc n 1, Nat.add_comm 1]; exact steps (i + 1) op at')
      (fun i op at' => by rw [Nat.add_assoc n 1, Nat.add_comm 1]; exact defs (i + 1) op at')
      (fun reg m => by
        rcases List.mem_append.mp m with m | m
        · exact numbered.mono (by omega) reg m
        · obtain rfl := List.mem_singleton.mp m
          exact ⟨position n + 3, here.trans (congrArg some (Nat.add_assoc ..)), by omega⟩) tail
    rw [next] at insts size
    rw [Nat.add_assoc n 1, Nat.add_comm 1] at size done
    refine ⟨(wrap_ok (read_ok numbered (in_scope readsL) ranL) (read_ok numbered (in_scope readsR) ranR)).append insts, ?_, done⟩
    rw [List.flatten_cons, List.length_append, List.length_cons, ← size, ← Nat.add_assoc]; rfl
  | @overflow regs rest out o r flag left right readsL readsR _ ih =>
    intro n groups steps defs numbered ran
    obtain ⟨group, more, head, tail, rfl⟩ := step ran
    obtain ⟨l', ranL, head⟩ := bind_ok (show (emitRead (sliceLanguage slice) norm left >>= fun l =>
      emitRead (sliceLanguage slice) norm right >>= fun r => pure (checkedOpExpansion .add .u8 (base + position n) l r)) =
        .ok group from head)
    obtain ⟨r', ranR, head⟩ := bind_ok head
    cases head
    have next : position (n + 1) = position n + 6 := steps 0 _ rfl
    have here := defs 0 _ rfl r 3 (.head _)
    have there := defs 0 _ rfl flag 5 (.tail _ (.head _))
    obtain ⟨insts, size, done⟩ := ih (n := n + 1)
      (fun i op at' => by rw [Nat.add_assoc n 1, Nat.add_comm 1]; exact steps (i + 1) op at')
      (fun i op at' => by rw [Nat.add_assoc n 1, Nat.add_comm 1]; exact defs (i + 1) op at')
      (fun reg m => by
        rcases List.mem_append.mp m with m | m
        · exact numbered.mono (by omega) reg m
        rcases List.mem_cons.mp m with rfl | m
        · exact ⟨position n + 3, here.trans (congrArg some (Nat.add_assoc ..)), by omega⟩
        · obtain rfl := List.mem_singleton.mp m
          exact ⟨position n + 5, there.trans (congrArg some (Nat.add_assoc ..)), by omega⟩) tail
    rw [next] at insts size
    rw [Nat.add_assoc n 1, Nat.add_comm 1] at size done
    refine ⟨(checked_ok (read_ok numbered (in_scope readsL) ranL) (read_ok numbered (in_scope readsR) ranR)).append insts, ?_, done⟩
    rw [List.flatten_cons, List.length_append, List.length_cons, ← size, ← Nat.add_assoc]; rfl

/-! ## The numbering of registers -/

private theorem flatMap_indexed {α β : Type} {F : Nat × α → List β} {G : α → List β} {xs : List α}
    (each : ∀ i, ∀ x ∈ xs, F (i, x) = G x) : (indexed xs).flatMap F = xs.flatMap G := by
  have from' : ∀ (xs : List α) n, (∀ i, ∀ x ∈ xs, F (i, x) = G x) → (indexedFrom n xs).flatMap F = xs.flatMap G := by
    intro xs
    induction xs with
    | nil => exact fun _ _ => rfl
    | cons x xs ih =>
      intro n each
      rw [indexedFrom, List.flatMap_cons, List.flatMap_cons, each n x (.head _), ih _ fun i y m => each i y (.tail _ m)]
  exact from' xs 0 each

private theorem defined {regs out : Regs} {body : Register.Body slice} (ok : BodyOk regs body out) :
    (body.flatMap fun op => (instDefs op).map Prod.fst) = bodyIds body := by
  induction ok with
  | nil => rfl
  | add _ _ _ ih | overflow _ _ _ ih => exact congrArg (_ ++ ·) ih

section Graph

variable {graph : BIRGraph (EarlyLowering slice)} {n : Nat}

/-- The normalized graph (`Tree.normalizeGraph_tree`). -/
abbrev normal (graph : BIRGraph (EarlyLowering slice)) : NormGraph (EarlyLowering slice) :=
  ⟨0, false, graph.blocks.toList.map normalBlock⟩

private theorem register (tree : Tree graph n) {id value : Nat} (listed : (id, value) ∈ regIds (normal graph)) :
    regId (normal graph) id = some value := by
  refine AList.lookup_of_mem ?_ listed
  have keys : List.map Prod.fst (regIds (normal graph)) =
      graph.blocks.toList.flatMap fun block => block.params.map (·.2.id) ++ bodyIds block.body := by
    rw [regIds, List.map_flatMap, flatMap_indexed (G := fun block : NormBlock (EarlyLowering slice) =>
      block.params.map (·.2.id) ++ block.body.flatMap fun op => (instDefs op).map Prod.fst) fun j block _ => ?_]
    · rw [List.flatMap_map, List.flatMap_def, List.flatMap_def]
      congr 1
      refine List.map_congr_left fun block m => ?_
      obtain ⟨_, code, -⟩ := tree.code block m
      exact congrArg (_ ++ ·) (defined code)
    · dsimp only
      rw [List.map_append, List.map_flatMap, flatMap_indexed fun i op _ => by
        dsimp only; rw [List.map_map]; exact List.map_congr_left fun _ _ => rfl]
      congr 1
      have from' : ∀ (params : List (Sigma (SSAValue EarlyTy))) (value : Nat → Nat) k,
          ((indexedFrom k params).map fun p => (p.2.2.id, value p.1)).map Prod.fst = params.map (·.2.id) := by
        intro params value
        induction params with
        | nil => exact fun _ => rfl
        | cons p params ih => intro k; simp only [indexedFrom, List.map_cons, ih]
      exact from' block.params (fun k => if j == 0 then k else blockBase (normal graph) j + k) 0
  exact keys ▸ tree.defs

/-! ## One block -/

/-- What `Body` needs of the block emitted for `block`, the `j`-th. -/
private structure Emitted (graph : BIRGraph (EarlyLowering slice)) (j : Nat) (block : BIRBlock (EarlyLowering slice))
    (emitted : Source.Block) : Prop where
  size : size emitted = blockSize j (normalBlock block)
  ok : BlockOk (blockBase (normal graph) j) emitted
  successors : successors emitted.terminator = (targets block).map (· + 1)
  ending : ∃ out, EndingReads out block.ending ∧
    Numbered (regId (normal graph)) (blockBase (normal graph) j) (LCBComplete.size emitted) out
  phis : ∀ phi ∈ emitted.phis, j ≠ 0 ∧ ∃ k, emitPhi (sliceLanguage slice) (normal graph) j k = .ok phi

private theorem emitted (tree : Tree graph n) {j : Nat} {block : BIRBlock (EarlyLowering slice)} {out : Source.Block}
    (at' : graph.blocks.toList[j]? = some block)
    (ran : emitBlock (sliceLanguage slice) (normal graph) (j, normalBlock block) = .ok out) : Emitted graph j block out := by
  obtain ⟨phis, groups, terminator, phisRan, instsRan, termRan, rfl⟩ := emitBlock_ok_inv ran
  obtain ⟨scope, code, reads⟩ := tree.code block (List.mem_of_getElem? at')
  have inNormal : (normal graph).blocks[j]? = some (normalBlock block) := by simp [at']
  have phiAt : phis.length = blockPhiCount j (normalBlock block) ∧ ∀ (k : Nat) phi, phis[k]? = some phi →
      j ≠ 0 ∧ emitPhi (sliceLanguage slice) (normal graph) j k = .ok phi := by
    by_cases first : j = 0
    · subst first; cases phisRan; exact ⟨rfl, nofun⟩
    · rw [ite_eq_right (by simpa using first)] at phisRan
      obtain ⟨length, each⟩ := mapM_except_getElem? phisRan
      rw [indexed_length] at length
      refine ⟨length.trans (ite_eq_right (by simpa using first)).symm, fun k phi atK => ⟨first, ?_⟩⟩
      have inside : k < (normalBlock block).params.length := length ▸ (List.getElem?_eq_some_iff.mp atK).1
      obtain ⟨phi', here, made⟩ := each (i := k) (x := (k, (normalBlock block).params[k])) 
        ((getElem?_indexed ..).trans (congrArg _ (List.getElem?_eq_getElem inside)))
      cases atK.symm.trans here
      exact made
  have regs : Numbered (regId (normal graph)) (blockBase (normal graph) j)
      (instBase j (normalBlock block) 0) (paramRegs block.params) := by
    intro r m
    obtain ⟨param, inParams, rfl⟩ := List.mem_map.mp m
    obtain ⟨k, atK⟩ := List.mem_iff_getElem?.mp inParams
    have inside := (List.getElem?_eq_some_iff.mp atK).1
    have first : j ≠ 0 := by
      rintro rfl
      rw [tree.entryParams block at'] at inside
      exact Nat.not_lt_zero k inside
    refine ⟨k, register tree ?_, by simpa [instBase, blockPhiCount, first, normalBlock] using inside⟩
    refine List.mem_flatMap.mpr ⟨(j, normalBlock block), getElem?_indexed_mem inNormal, List.mem_append_left _ ?_⟩
    exact List.mem_map.mpr ⟨(k, param), getElem?_indexed_mem atK, by simp [first]⟩
  obtain ⟨insts, size, numbered⟩ := body_ok code (n := 0) (position := instBase j (normalBlock block))
    (fun i op atI => by
      have atI : (normalBlock block).body[i]? = some op := atI
      rw [Nat.zero_add, instBase, instBase, List.take_add_one, atI]
      simp [List.sum_append, Nat.add_assoc])
    (fun i op atI r off m => register tree (by
      rw [Nat.zero_add]
      refine List.mem_flatMap.mpr ⟨(j, normalBlock block), getElem?_indexed_mem inNormal, List.mem_append_right _ ?_⟩
      exact List.mem_flatMap.mpr ⟨(i, op), getElem?_indexed_mem atI, List.mem_map.mpr ⟨(r, off), m, rfl⟩⟩))
    regs instsRan
  have first : instBase j (normalBlock block) 0 = phis.length := by rw [phiAt.1]; simp [instBase]
  have whole : instBase j (normalBlock block) (0 + block.body.length) = blockSize j (normalBlock block) := by
    rw [Nat.zero_add, instBase, blockSize, List.take_of_length_le (by exact Nat.le_refl _)]
  rw [first] at insts size
  rw [whole] at size numbered
  have sizes : LCBComplete.size ⟨phis.toArray, groups.flatten.toArray, terminator⟩ = blockSize j (normalBlock block) := by
    simpa [LCBComplete.size] using size
  have term : TerminatorOk (blockBase (normal graph) j) (blockBase (normal graph) j + blockSize j (normalBlock block)) terminator ∧
      successors terminator = (targets block).map (· + 1) := by
    obtain ⟨_, _, _, ending, _⟩ := block
    cases ending with
    | trap => cases termRan; exact ⟨rfl, rfl⟩
    | jump => cases termRan; exact ⟨trivial, rfl⟩
    | ret value =>
      obtain ⟨_, rfl, read, rfl, inScope⟩ := reads
      obtain ⟨operand, read', made⟩ := bind_ok termRan
      cases made
      exact ⟨read_ok numbered (in_scope inScope) read', rfl⟩
    | branch =>
      obtain ⟨⟨flag, rfl, inScope⟩, -⟩ := reads
      obtain ⟨operand, read', made⟩ := bind_ok termRan
      cases made
      exact ⟨read_ok numbered (fun v same => by cases same; exact ⟨_, inScope⟩) read', rfl⟩
  refine ⟨sizes, ⟨fun k phi atK => ?_, ?_, by rw [sizes]; exact term.1⟩, term.2, ⟨scope, reads, by rw [sizes]; exact numbered⟩,
    fun phi m => ?_⟩
  · obtain ⟨-, made⟩ := phiAt.2 k phi (by simpa using atK)
    obtain ⟨_, -, made⟩ := bind_ok made
    cases made
    exact ⟨rfl, rfl⟩
  · intro i inst atI
    exact insts i inst (by simpa using atI)
  · obtain ⟨k, atK⟩ := List.mem_iff_getElem?.mp (by simpa using m : phi ∈ phis)
    exact ⟨(phiAt.2 k phi atK).1, k, (phiAt.2 k phi atK).2⟩

/-! ## The one incoming edge -/

private theorem edgesTo_length (t p : Nat) (block : BIRBlock (EarlyLowering slice)) :
    (edgesTo (t + 1) p (normalBlock block).term).length = (targets block).count t := by
  obtain ⟨_, _, _, ending, _⟩ := block
  cases ending with
  | ret | trap => rfl
  | jump edge =>
    change (if edge.target.id + 1 == t + 1 then _ else _ : List _).length = [edge.target.id].count t
    by_cases same : edge.target.id = t <;> simp [same]
  | branch test yes no =>
    change ((if yes.target.id + 1 == t + 1 then _ else _ : List _) ++
      (if no.target.id + 1 == t + 1 then _ else _ : List _)).length = [yes.target.id, no.target.id].count t
    by_cases first : yes.target.id = t <;> by_cases second : no.target.id = t <;> simp [first, second]

private theorem incoming_one (tree : Tree graph n) {t : Nat} (inside : t < n) :
    ∃ edge, incomingEdges (normal graph) (t + 1) = [edge] := by
  refine List.length_eq_one_iff.mp ?_
  have from' : ∀ (blocks : List (BIRBlock (EarlyLowering slice))) k,
      ((indexedFrom k (blocks.map normalBlock)).flatMap fun p => edgesTo (t + 1) p.1 p.2.term).length =
        (blocks.flatMap targets).count t := by
    intro blocks
    induction blocks with
    | nil => exact fun _ => rfl
    | cons block blocks ih =>
      intro k
      simp only [List.map_cons, indexedFrom, List.flatMap_cons, List.length_append, List.count_append, ih, edgesTo_length]
  refine (from' _ 0).trans ?_
  rw [tree.edges]
  exact List.nodup_range.count.trans (ite_eq_left (List.mem_range.mpr inside))

/-- What an edge of `block` passes is in scope at its end. -/
private theorem passed {t p : Nat} {scope : Regs} {arg : PhiEdgeArg (EarlyLowering slice)}
    {block : BIRBlock (EarlyLowering slice)} (reads : EndingReads scope block.ending)
    (inEdges : (p, arg) ∈ edgesTo t p (normalBlock block).term) :
    ∃ args, arg = .reads args ∧ ∀ a ∈ args, ArgOk scope a := by
  obtain ⟨_, _, _, ending, _⟩ := block
  have one {c : Prop} [Decidable c] {args} (m : (p, arg) ∈ if c then [(p, PhiEdgeArg.reads args)] else []) :
      arg = .reads args := by
    split at m
    · exact congrArg Prod.snd (List.mem_singleton.mp m)
    · cases m
  cases ending with
  | ret | trap => cases inEdges
  | jump edge => exact ⟨_, one inEdges, by rw [show edge.arguments = [] from reads]; exact nofun⟩
  | branch test yes no =>
    obtain ⟨-, none, args⟩ := reads
    rcases List.mem_append.mp inEdges with m | m
    · exact ⟨_, one m, by rw [none]; exact nofun⟩
    · exact ⟨_, one m, args⟩

private theorem phi_one {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {lower : {ty : language.operands.Ty} → SSARead language.operands.Ty lang.literal ty → Except StageFailure Source.Operand}
    {p base k : Nat} {args : List (Sigma (SSARead language.operands.Ty lang.literal))} {phi : Source.Phi}
    (made : emitPhiWith language lower [(p, .reads args)] base k = .ok phi) :
    ∃ a value, args[k]? = some a ∧ lower a.2 = .ok value ∧ phi.incoming = #[(p, value)] := by
  unfold emitPhiWith at made
  obtain ⟨arms, ran, made⟩ := bind_ok made
  cases made
  rw [List.mapM_cons] at ran
  obtain ⟨arm, armRan, ran⟩ := bind_ok ran
  cases ran
  dsimp only at armRan
  split at armRan
  · rename_i found
    obtain ⟨value, read, armRan⟩ := bind_ok armRan
    cases armRan
    exact ⟨_, value, found, read, rfl⟩
  · cases armRan

/-! ## The function -/

/-- **The body emitted for the graph of a slice-0 program is a `Body`.** -/
theorem body_of_tree (tree : Tree graph n) {f : Source.Function}
    (ran : adaptGraph (sliceLanguage slice) graph = .ok f) : Body f := by
  unfold adaptGraph at ran
  obtain ⟨norm, normalized, ran⟩ := bind_ok ran
  obtain rfl : normal graph = norm := Except.ok.inj (tree.normalizeGraph_tree.symm.trans normalized)
  obtain ⟨blocks, emittedAll, made⟩ := bind_ok ran
  cases made
  obtain ⟨length, each⟩ := mapM_except_getElem? emittedAll
  have length : blocks.length = n + 1 :=
    length.trans ((indexed_length _).trans ((List.length_map _).trans tree.length))
  have at_ : ∀ (j : Nat) block, graph.blocks.toList[j]? = some block →
      ∃ out, blocks[j]? = some out ∧ Emitted graph j block out := by
    intro j block at'
    obtain ⟨out, here, ran⟩ := each (i := j) (x := (j, normalBlock block)) 
      ((getElem?_indexed ..).trans (congrArg _ ((List.getElem?_map ..).trans (congrArg _ at'))))
    exact ⟨out, here, emitted tree at' ran⟩
  have source : ∀ (j : Nat) out, blocks[j]? = some out →
      ∃ block, graph.blocks.toList[j]? = some block ∧ Emitted graph j block out := by
    intro j out here
    have inside : j < graph.blocks.toList.length := by
      rw [tree.length, ← length]; exact (List.getElem?_eq_some_iff.mp here).1
    obtain ⟨out', here', facts⟩ := at_ j _ (List.getElem?_eq_getElem inside)
    cases here.symm.trans here'
    exact ⟨_, List.getElem?_eq_getElem inside, facts⟩
  have sizes : blocks.map size = (indexed (normal graph).blocks).map fun p => blockSize p.1 p.2 := by
    apply List.ext_getElem?
    intro j
    rw [List.getElem?_map, List.getElem?_map, getElem?_indexed, List.getElem?_map]
    cases at' : graph.blocks.toList[j]? with
    | none =>
      rw [List.getElem?_eq_none (by rw [length, ← tree.length]; exact List.getElem?_eq_none_iff.mp at')]; rfl
    | some block =>
      obtain ⟨out, here, facts⟩ := at_ j block at'
      rw [here]
      exact congrArg some facts.size
  have starts : ∀ j, start blocks j = blockBase (normal graph) j := by
    intro j
    rw [start, List.map_take, sizes, ← List.map_take, blockBase, Nat.zero_add]
  have edges : blocks.flatMap (successors ·.terminator) = List.range' 1 n := by
    have pointwise : blocks.map (successors ·.terminator) = graph.blocks.toList.map fun b => (targets b).map (· + 1) := by
      apply List.ext_getElem?
      intro j
      rw [List.getElem?_map, List.getElem?_map]
      cases at' : graph.blocks.toList[j]? with
      | none =>
        rw [List.getElem?_eq_none (by rw [length, ← tree.length]; exact List.getElem?_eq_none_iff.mp at')]; rfl
      | some block =>
        obtain ⟨out, here, facts⟩ := at_ j block at'
        rw [here]
        exact congrArg some facts.successors
    rw [List.flatMap_def, pointwise, ← List.flatMap_def, ← List.map_flatMap, tree.edges, List.range'_eq_map_range]
    exact List.map_congr_left fun _ _ => Nat.add_comm ..
  refine ⟨rfl, rfl, ?_, by simp [length], fun j out here => ?_, fun j out here phi inPhis => ?_, fun j out here t goes => ?_, ?_⟩
  · change Array.replicate (valueCount (normal graph)) _ = Array.replicate (blocks.map size).sum _
    rw [sizes, valueCount, Nat.zero_add]
  · obtain ⟨block, -, facts⟩ := source j out (by simpa using here)
    change BlockOk (start blocks j) out
    rw [starts]; exact facts.ok
  · obtain ⟨block, at', facts⟩ := source j out (by simpa using here)
    obtain ⟨notEntry, k, made⟩ := facts.phis phi inPhis
    obtain ⟨t, rfl⟩ := Nat.exists_eq_add_one_of_ne_zero notEntry
    have inside : t < n := by
      have := (List.getElem?_eq_some_iff.mp at').1
      rw [tree.length] at this; omega
    obtain ⟨⟨p, arg⟩, only⟩ := incoming_one tree inside
    have listed : (p, arg) ∈ incomingEdges (normal graph) (t + 1) := only ▸ .head _
    obtain ⟨⟨p', source'⟩, inNormal, inEdges⟩ := List.mem_flatMap.mp listed
    obtain rfl : p = p' := edgesTo_fst _ inEdges
    obtain ⟨pred, atP, rfl⟩ := Option.map_eq_some_iff.mp
      ((List.getElem?_map ..).symm.trans (mem_indexed_getElem? inNormal).2)
    obtain ⟨predOut, herePred, predFacts⟩ := at_ p pred atP
    obtain ⟨scope, reads, numbered⟩ := predFacts.ending
    have inTargets : t ∈ targets pred := List.count_pos_iff.mp (by
      rw [← edgesTo_length t p pred]; exact List.length_pos_of_mem inEdges)
    have inSuccessors : t + 1 ∈ successors predOut.terminator := by
      rw [predFacts.successors]; exact List.mem_map_of_mem inTargets
    have made := (congrArg (fun edges => emitPhiWith (sliceLanguage slice) (lang := EarlyLowering slice)
      (emitRead (sliceLanguage slice) (normal graph)) edges (blockBase (normal graph) (t + 1)) k) only).symm.trans made
    obtain ⟨args, rfl, good⟩ := passed reads inEdges
    obtain ⟨a, value, inArgs, read, incoming⟩ := phi_one made
    refine ⟨p, predOut, value, by simpa using herePred, inSuccessors, incoming, ?_⟩
    change Reads (start blocks p) (start blocks p + size predOut) value
    rw [starts]
    obtain ⟨_, rfl, inScope⟩ := good a (List.mem_of_getElem? inArgs)
    exact read_ok numbered (in_scope inScope) read
  · obtain ⟨block, at', facts⟩ := source j out (by simpa using here)
    rw [facts.successors] at goes
    obtain ⟨t', inTargets, rfl⟩ := List.mem_map.mp goes
    exact Nat.lt_succ_of_le (tree.forward j block at' t' inTargets)
  · change blocks.flatMap _ = List.range' 1 (blocks.toArray.size - 1)
    rw [edges]; simp [length]

end Graph

end Concrete.Backend.LCBComplete
