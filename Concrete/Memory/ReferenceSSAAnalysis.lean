import Concrete.Interfaces.Pipeline
import Concrete.Interfaces.Contracts

/-! Storage classification, live-in slots and residual-add recognition shared by
the reference lowering and the temporary registry bridge. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

abbrev EarlyLang (slice : Slice) : CoreLanguage := sliceLanguage slice
abbrev EarlyLowering (slice : Slice) : LoweringLanguage EarlyTy := sliceLoweringLanguage slice
abbrev EarlyMem (slice : Slice) (profile : Profile) := Memory (EarlyLowering slice) profile

abbrev EarlyMemBlock (slice : Slice) := MemoryBlock (EarlyLowering slice)
abbrev EarlyMemGraph (slice : Slice) := MemoryGraph (EarlyLowering slice)

/-- Rule cited when an off-domain Memory program with an `.invalid` terminator is passed. -/
def invalidTerminatorRule : RuleId := ⟨``Terminator.invalid, 1⟩

/-- Rule cited when the graph cannot be promoted or the candidate fails register formation. -/
def invalidMemoryRule : RuleId := ⟨``Memory.HandoffWF, 1⟩

/-- Rule cited when a residual plain add does not have `[intTy t, intTy t] -> intTy t` shape. -/
def malformedResidualAddRule : RuleId := ⟨``MemoryInst.ResidualPlainAdd, 1⟩

/-- Boolean test for whether a check list carries a residual overflow check. -/
def hasResidualOverflow (checks : List OperationCheck) : Bool :=
  checks.any fun c => c.disposition == .residual && c.trap == .overflow

theorem hasResidualOverflow_eq_true_iff (checks : List OperationCheck) :
    hasResidualOverflow checks = true ↔
      ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow := by
  unfold hasResidualOverflow
  rw [List.any_eq_true]
  constructor
  · rintro ⟨c, hc, hcond⟩
    have hb := Bool.and_eq_true_iff.mp hcond
    exact ⟨c, hc, eq_of_beq hb.1, eq_of_beq hb.2⟩
  · rintro ⟨c, hc, hd, ht⟩
    exact ⟨c, hc, by simp [hd, ht]⟩

/-- Boolean test matching `MemoryInst.HasResidualAdd`. -/
def hasResidualAddBool {slice : Slice} : MemoryInst (EarlyLowering slice) → Bool
  | @MemoryInst.op _ _ (.arithmetic (.plain .add)) _ _ _ _ _ checks _ =>
    hasResidualOverflow checks
  | _ => false

theorem hasResidualAddBool_eq_true_iff {slice : Slice} (inst : MemoryInst (EarlyLowering slice)) :
    hasResidualAddBool inst = true ↔ inst.HasResidualAdd := by
  cases inst with
  | @op opcode _ _ _ _ _ checks _ =>
    cases opcode with
    | read => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
    | named _ => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
    | arithmetic mop =>
      cases mop with
      | wrapping _ => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
      | saturating _ => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
      | plain aop =>
        cases aop with
        | add => exact hasResidualOverflow_eq_true_iff checks
        | sub | mul | div | rem | shl | shr => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
  | bind _ _ | assign _ _ | addWithOverflow _ _ _ _ _ | beginLifetime _ | endLifetime _
  | destructure _ _ | call _ _ _ _ =>
    simp [hasResidualAddBool, MemoryInst.HasResidualAdd]

/-- Classify residual checks by the opcode and operand signature. The malformed branch covers off-domain operation signatures. -/
inductive ResidualPlainAddView (slice : Slice) :
    MemoryInst (EarlyLowering slice) → Type where
  | residual (t : IntTy)
      (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
      (lhs rhs : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
      (op : (EarlyLowering slice).operation (.arithmetic (.plain .add))
        [(EarlyLowering slice).intTy t, (EarlyLowering slice).intTy t]
        ((EarlyLowering slice).intTy t))
      (checks : List OperationCheck)
      (addresses : List (Sigma (MemoryPlace EarlyTy)))
      (hRes : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow) :
      ResidualPlainAddView slice
        (.op (opcode := .arithmetic (.plain .add))
          (types := [(EarlyLowering slice).intTy t, (EarlyLowering slice).intTy t])
          (ty := (EarlyLowering slice).intTy t)
          dst op (.cons lhs (.cons rhs .nil)) checks addresses)
  | other {inst : MemoryInst (EarlyLowering slice)}
      (hNot : ¬ inst.HasResidualAdd) :
      ResidualPlainAddView slice inst
  | malformed {inst : MemoryInst (EarlyLowering slice)}
      (hRes : inst.HasResidualAdd) :
      ResidualPlainAddView slice inst

def classifyPlainAdd {slice : Slice} {types ty}
    (dst : MemoryPlace EarlyTy ty)
    (op : (EarlyLowering slice).operation (.arithmetic (.plain .add)) types ty)
    (args : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types)
    (checks : List OperationCheck) (addresses : List (Sigma (MemoryPlace EarlyTy)))
    (residual : { result : Bool // result = hasResidualOverflow checks }) :
    ResidualPlainAddView slice (.op dst op args checks addresses) :=
  if h : residual.val = true then
    have hRes : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow :=
      (hasResidualOverflow_eq_true_iff checks).mp (residual.property.symm.trans h)
    match types, ty, dst, op, args with
    | [.scalar (.int t1), .scalar (.int t2)], .scalar (.int t3), dst, op,
        .cons lhs (.cons rhs .nil) =>
      if h1 : t1 = t3 then
        if h2 : t2 = t3 then
          match t1, t2, h1, h2, op, lhs, rhs with
          | _, _, rfl, rfl, op, lhs, rhs =>
            .residual t3 dst lhs rhs op checks addresses hRes
        else .malformed hRes
      else .malformed hRes
    | _, _, _, _, _ => .malformed hRes
  else
    .other (fun hRes => h (residual.property.trans ((hasResidualOverflow_eq_true_iff checks).mpr hRes)))

/-- Classify a `MemoryInst` into a well-typed residual plain add, a non-residual
instruction, or a malformed residual add. -/
def classifyResidualAdd {slice : Slice} :
    (inst : MemoryInst (EarlyLowering slice)) → ResidualPlainAddView slice inst
  | @MemoryInst.op _ _ (.arithmetic (.plain .add)) types ty dst op args checks addresses =>
    classifyPlainAdd dst op args checks addresses ⟨_, rfl⟩
  | .bind .. => .other (by intro h; exact h)
  | .assign .. => .other (by intro h; exact h)
  | .op (opcode := .read) .. => .other (by intro h; exact h)
  | .op (opcode := .named _) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .sub)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .mul)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .div)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .rem)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .shl)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .shr)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.wrapping _)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.saturating _)) .. => .other (by intro h; exact h)
  | .addWithOverflow .. => .other (by intro h; exact h)
  | .beginLifetime .. => .other (by intro h; exact h)
  | .endLifetime .. => .other (by intro h; exact h)
  | .destructure .. => .other (by intro h; exact h)
  | .call .. => .other (by intro h; exact h)

theorem classifyResidualAdd_plain {slice : Slice}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)}
    {l r : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)}
    {op checks addresses}
    (active : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow) :
    classifyResidualAdd (.op dst op (.cons l (.cons r .nil)) checks addresses) =
      .residual t dst l r op checks addresses active := by
  have residual := (hasResidualOverflow_eq_true_iff checks).mpr active
  unfold classifyResidualAdd classifyPlainAdd
  dsimp only
  rw [dite_eq_left residual]
  cases t <;> with_unfolding_all rfl

def virtualParamsOf (params : List (Sigma (MemoryPlace EarlyTy))) :
    List (PlaceId × EarlyTy) :=
  params.filterMap fun ⟨ty, p⟩ =>
    match p.storage with
    | .virtual => some (p.logical.root, ty)
    | .materialized => none

def mergeIncomingSlots (params live : List (PlaceId × EarlyTy)) : List (PlaceId × EarlyTy) :=
  params ++ live.filter fun fact => !(params.any (·.1 == fact.1))

/-- Inline the slot projection so planning shares the live-in analysis with the root list. -/
@[inline] def incomingSlots {slice : Slice} (graph : EarlyMemGraph slice) (b : EarlyMemBlock slice) :
    List (PlaceId × EarlyTy) :=
  let params := virtualParamsOf b.params
  let incoming := MemoryGraph.incomingBindings graph (sliceLanguage slice).operands.isCopy b.id
  mergeIncomingSlots params incoming

def freshEdgeId {slice : Slice} (g : EarlyMemGraph slice) (next : Nat) : BlockId :=
  ⟨g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) next⟩

/-- Physical locals retain their source order when virtual slots leave the frame. -/
def physicalLocals (storage : AList FnId (AList PlaceId StorageClass)) (fn : FnId) (ls : LocalTypes EarlyTy) :=
  ls.filter fun p => AList.lookup ((AList.lookup storage fn).getD []) p.1 == some .materialized

end Concrete.Memory.ReferenceSSA

#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.ResidualPlainAddView.malformed.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.ResidualPlainAddView.other.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.ResidualPlainAddView.residual.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.virtualParamsOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.incomingSlots.eq_1
