import Concrete.Evidence.Tree
import Concrete.Interfaces.Carriers
import ConcreteSpec.Proofs.Ident

/-!
# Canonical carrier codecs (R-0743 step 7d.4, ISS-0160)

The canonical trees (`Concrete.Evidence.Tree`) of every carrier a certificate records a digest of:
the BIR, the trap table, the LCB source function and job, the LCB input and the LLVM modules,
and of every type they contain. They replace the `Repr` text the test codec hashed, which the
kernel could not evaluate (`Format.pretty` is `partial`): every encoder here is a structural
recursion, so the kernel evaluates the canonical encoding of a recomputed carrier.

## The rule

Every type is written as nested pairs and sums of its fields, as `Canonical.ofEquiv` through the
base instances gives:

* a structure is the pair of its first field and the rest, in declaration order (a one-field
  structure is its field);
* an inductive type is a sum whose `i`-th right nesting is the `i`-th constructor, holding the pair
  of that constructor's arguments, implicit indices first (a constructor without arguments holds
  `()`); a finite enumeration is `nat` of its constructor index (`Canonical.ofEnum`);
* an indexed family at a known index omits the index (a value of `SSARead Ty L ty` is written
  without `ty`); wherever an index is not determined by what precedes it (a `Sigma`, a constructor's
  implicit arguments) it is written first. So two carriers that differ only in a type, a name or
  a layout have different encodings;
* a value with an invariant is written as its data and read back through the invariant's
  decision procedure (`Canonical.ofEmbedding`): a module path is nonempty, a source path passes
  local admission (`SourcePath.RawOk`), a project passes project admission
  (`SourcePath.Project.check`, sound and complete by `check_safety` and `check_progress`); a
  loaded file is its path and source (its position table is determined by the source).

Recursive types (`Layout`) follow the same rule, written by hand with structural recursion.

## Extensibility

The BIR codec is generic over the lowering language's type vocabulary and its operation
annotations (`birCanonical`): a slice whose lowering language has other types or annotations
supplies their instances and reuses the rest. Slice 0's is `sliceLoweringLanguage`, whose
annotations are `Unit`.
-/

namespace Concrete.Evidence.Carriers

open Wire Canonical
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

/-! ## Identifiers and names -/

instance : Canonical ConcreteSpec.Name := ofEquiv (β := String) (fun s => ⟨s⟩) (·.text) (fun _ => rfl)
instance : Canonical PackageVersion := ofEquiv (β := ConcreteSpec.Name) (fun n => ⟨n⟩) (·.token) (fun _ => rfl)
instance : Canonical PackageId :=
  ofEquiv (β := ConcreteSpec.Name × PackageVersion) (fun (n, v) => ⟨n, v⟩) (fun p => (p.name, p.version)) (fun _ => rfl)

/-- A module: its package and its path, which must be nonempty. -/
instance : Canonical ModuleId :=
  ofEmbedding (β := PackageId × List ConcreteSpec.Name)
    (fun (package, path) => if h : path = [] then none else some ⟨package, path, h⟩)
    (fun m => (m.package, m.path)) (fun m => by simp [m.path_nonempty])

instance : Canonical DeclId :=
  ofEquiv (β := ModuleId × ConcreteSpec.Name) (fun (m, n) => ⟨m, n⟩) (fun d => (d.module, d.name)) (fun _ => rfl)
instance : Canonical VariantId :=
  ofEquiv (β := DeclId × ConcreteSpec.Name) (fun (d, n) => ⟨d, n⟩) (fun v => (v.decl, v.name)) (fun _ => rfl)
instance : Canonical FieldOwner :=
  ofEquiv (β := DeclId ⊕ VariantId) (fun | .inl d => .struct d | .inr v => .variant v)
    (fun | .struct d => .inl d | .variant v => .inr v) (fun o => by cases o <;> rfl)
instance : Canonical FieldId :=
  ofEquiv (β := FieldOwner × ConcreteSpec.Name) (fun (o, n) => ⟨o, n⟩) (fun f => (f.owner, f.name)) (fun _ => rfl)
instance : Canonical FnId :=
  ofEquiv (β := ModuleId × ConcreteSpec.Name) (fun (m, n) => ⟨m, n⟩) (fun f => (f.module, f.name)) (fun _ => rfl)
instance : Canonical ConstId :=
  ofEquiv (β := ModuleId × ConcreteSpec.Name) (fun (m, n) => ⟨m, n⟩) (fun c => (c.module, c.name)) (fun _ => rfl)
instance : Canonical PlaceId := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.id) (fun _ => rfl)
instance : Canonical BlockId := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.id) (fun _ => rfl)
instance : Canonical SiteId := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.id) (fun _ => rfl)
instance : Canonical ConcreteSpec.Core.FileId := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.index) (fun _ => rfl)

instance : Canonical ConstructKind :=
  ofEnum (·.ctorIdx) [.skip, .binding, .assignment, .sequence, .block, .deferredCall, .conditional,
    .loop, .break, .continue, .return, .call, .primitive, .abort, .assertion, .assumption]
    (fun k => by cases k <;> rfl)
instance : Canonical SegmentName :=
  ofEquiv (β := ConcreteSpec.Name ⊕ ConcreteSpec.Name ⊕ Nat) (fun | .inl n => .named n | .inr (.inl l) => .pinned l | .inr (.inr k) => .ordinal k)
    (fun | .named n => .inl n | .pinned l => .inr (.inl l) | .ordinal k => .inr (.inr k))
    (fun s => by cases s <;> rfl)
instance : Canonical KeySegment :=
  ofEquiv (β := ConstructKind × SegmentName) (fun (k, n) => ⟨k, n⟩) (fun s => (s.kind, s.name)) (fun _ => rfl)
instance : Canonical FunctionRelativeKey :=
  ofEquiv (β := List KeySegment) (fun p => ⟨p⟩) (·.path) (fun _ => rfl)
instance : Canonical StableOwner :=
  ofEquiv (β := FnId ⊕ DeclId ⊕ ConstId)
    (fun | .inl f => .function f | .inr (.inl d) => .declaration d | .inr (.inr c) => .constant c)
    (fun | .function f => .inl f | .declaration d => .inr (.inl d) | .constant c => .inr (.inr c))
    (fun o => by cases o <;> rfl)
instance : Canonical StableKey :=
  ofEquiv (β := StableOwner × FunctionRelativeKey) (fun (o, r) => ⟨o, r⟩) (fun k => (k.owner, k.relative))
    (fun _ => rfl)

instance : Canonical FileSpan :=
  ofEquiv (β := ConcreteSpec.Core.FileId × Nat × Nat × Nat × Nat) (fun (f, s, e, l, c) => ⟨f, s, e, l, c⟩)
    (fun s => (s.file, s.startOffset, s.endOffset, s.line, s.col)) (fun _ => rfl)
instance : Canonical Origin :=
  ofEquiv (β := SiteId × FileSpan × StableKey) (fun (o, l, k) => ⟨o, l, k⟩)
    (fun o => (o.operation, o.lexical, o.evidenceKey)) (fun _ => rfl)

/-! ## Scalars, types and layouts -/

instance : Canonical ConcreteSpec.Core.IntTy :=
  ofEnum (·.ctorIdx) [.i8, .i16, .i32, .i64, .u8, .u16, .u32, .u64] (fun t => by cases t <;> rfl)
instance : Canonical ConcreteSpec.IntTy :=
  ofEnum (·.ctorIdx) [.i8, .i16, .i32, .i64, .u8, .u16, .u32, .u64] (fun t => by cases t <;> rfl)
instance : Canonical ArithOp :=
  ofEnum (·.ctorIdx) [.add, .sub, .mul, .div, .rem, .shl, .shr] (fun o => by cases o <;> rfl)
instance : Canonical WrapOp := ofEnum (·.ctorIdx) [.add, .sub, .mul] (fun o => by cases o <;> rfl)
instance : Canonical MachineOp :=
  ofEquiv (β := ArithOp ⊕ WrapOp ⊕ WrapOp)
    (fun | .inl o => .plain o | .inr (.inl o) => .wrapping o | .inr (.inr o) => .saturating o)
    (fun | .plain o => .inl o | .wrapping o => .inr (.inl o) | .saturating o => .inr (.inr o))
    (fun o => by cases o <;> rfl)
instance : Canonical Operator :=
  ofEquiv (β := Unit ⊕ MachineOp ⊕ ConcreteSpec.Name)
    (fun | .inl () => .read | .inr (.inl o) => .arithmetic o | .inr (.inr n) => .named n)
    (fun | .read => .inl () | .arithmetic o => .inr (.inl o) | .named n => .inr (.inr n))
    (fun o => by cases o <;> rfl)
instance : Canonical CTy :=
  ofEquiv (β := ConcreteSpec.Core.IntTy ⊕ Unit ⊕ Unit ⊕ Unit)
    (fun | .inl t => .int t | .inr (.inl ()) => .bool | .inr (.inr (.inl ())) => .char
         | .inr (.inr (.inr ())) => .unit)
    (fun | .int t => .inl t | .bool => .inr (.inl ()) | .char => .inr (.inr (.inl ()))
         | .unit => .inr (.inr (.inr ())))
    (fun t => by cases t <;> rfl)
instance : Canonical EarlyTy :=
  ofEquiv (β := CTy ⊕ DeclId) (fun | .inl t => .scalar t | .inr d => .nominal d)
    (fun | .scalar t => .inl t | .nominal d => .inr d) (fun t => by cases t <;> rfl)
instance : Canonical ConcreteSpec.STy :=
  ofEquiv (β := ConcreteSpec.IntTy ⊕ Unit) (fun | .inl t => .int t | .inr () => .bool)
    (fun | .int t => .inl t | .bool => .inr ()) (fun t => by cases t <;> rfl)
instance : Canonical ConcreteSpec.StructDecl :=
  ofEquiv (β := ConcreteSpec.Name × Bool × List (ConcreteSpec.Name × ConcreteSpec.STy)) (fun (n, c, f) => ⟨n, c, f⟩)
    (fun d => (d.name, d.copy, d.fields)) (fun _ => rfl)

mutual
/-- A layout: the pair of its size and the pair of its alignment and its fields. -/
def layoutTree : Layout → Tree
  | ⟨size, align, fields⟩ => .node 0 [.nat size, .node 0 [.nat align, fieldsTree fields]]

/-- Layout fields: `nil` is the left `()`; `cons` the right pair of the name and the pair of the
offset and the pair of the child and the rest. -/
def fieldsTree : LayoutFields → Tree
  | .nil => .node 0 [.node 0 []]
  | .cons name offset child rest =>
    .node 1 [.node 0 [toTree name, .node 0 [.nat offset, .node 0 [layoutTree child, fieldsTree rest]]]]
end

mutual
def layoutOf : Tree → Option Layout
  | .node 0 [.nat size, .node 0 [.nat align, fields]] => (fieldsOf fields).map fun f => ⟨size, align, f⟩
  | _ => none

def fieldsOf : Tree → Option LayoutFields
  | .node 0 [.node 0 []] => some .nil
  | .node 1 [.node 0 [name, .node 0 [.nat offset, .node 0 [child, rest]]]] =>
    match ofTree name, layoutOf child, fieldsOf rest with
    | some name, some child, some rest => some (.cons name offset child rest)
    | _, _, _ => none
  | _ => none
end

mutual
theorem layoutOf_layoutTree : ∀ l : Layout, layoutOf (layoutTree l) = some l
  | ⟨size, align, fields⟩ => by simp [layoutTree, layoutOf, fieldsOf_fieldsTree fields]

theorem fieldsOf_fieldsTree : ∀ f : LayoutFields, fieldsOf (fieldsTree f) = some f
  | .nil => by simp [fieldsTree, fieldsOf]
  | .cons name offset child rest => by
    simp [fieldsTree, fieldsOf, layoutOf_layoutTree child, fieldsOf_fieldsTree rest]
end

instance : Canonical Layout := ⟨layoutTree, layoutOf, layoutOf_layoutTree⟩

/-! ## Source text, paths, files and projects -/

/-- Source text, as its bytes. -/
instance : Canonical SourceText :=
  ofEquiv (β := List UInt8) SourceText.ofBytes SourceText.toBytes SourceText.ofBytes_toBytes

/-- A source path, as its raw text, read back only if it passes local admission. -/
instance : Canonical SourcePath :=
  ofEmbedding (β := SourceText) (fun raw => if h : SourcePath.RawOk raw then some ⟨raw, h⟩ else none)
    (·.raw) (fun p => by simp [p.valid])

theorem File.load_path_source (f : File) : File.load f.path f.source = f := by
  cases f
  rename_i same
  subst same
  rfl

/-- A loaded file, as its path and source; its position table is determined by the source. -/
instance : Canonical File :=
  ofEquiv (β := SourcePath × SourceText) (fun (p, s) => File.load p s) (fun f => (f.path, f.source))
    File.load_path_source

theorem Project.load_entries (p : Project) (admitted) : Project.load p.entries admitted = p := by
  cases p
  rename_i same
  subst same
  rfl

/-- Read back a project's files if they pass project admission. -/
def projectOf (entries : Array File) : Option Project :=
  match h : SourcePath.Project.check (entries.toList.map File.path) with
  | .ok () => some (Project.load entries (SourcePath.Project.check_safety _ h))
  | .error _ => none

theorem projectOf_entries (p : Project) : projectOf p.entries = some p := by
  unfold projectOf
  split
  · rw [Project.load_entries]
  · rename_i refused
    rw [SourcePath.Project.check_progress _ p.admitted] at refused
    cases refused

/-- A project, as its loaded files in order. -/
instance : Canonical Project := ofEmbedding (β := Array File) projectOf (·.entries) projectOf_entries

/-! ## Traps -/

instance : Canonical TrapKind :=
  ofEnum (·.ctorIdx) [.overflow, .divisionByZero, .invalidShift, .outOfBounds, .invalidRange, .abort]
    (fun k => by cases k <;> rfl)
instance : Canonical TrapEntry :=
  ofEquiv (β := TrapKind × Origin) (fun (k, o) => ⟨k, o⟩) (fun e => (e.kind, e.origin)) (fun _ => rfl)
instance : Canonical TrapIndex := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.index) (fun _ => rfl)

/-- The trap table's codec. -/
abbrev trapTable : Wire.Codec TrapTable := codec TrapTable

/-! ## The BIR -/

section BIR

variable {Ty : Type} [Canonical Ty]

instance (ty : Ty) : Canonical (Literal Ty ty) :=
  ofEquiv (β := List UInt8) (fun e => ⟨e⟩) (·.encoding) (fun _ => rfl)
instance (ty : Ty) : Canonical (SSAValue Ty ty) := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.id) (fun _ => rfl)
instance (ty : Ty) : Canonical (Place Ty ty) :=
  ofEquiv (β := PlaceId × List FieldId) (fun (r, p) => ⟨r, p⟩) (fun p => (p.root, p.path)) (fun _ => rfl)

instance {L : Ty → Type} [∀ t, Canonical (L t)] (ty : Ty) : Canonical (SSARead Ty L ty) :=
  ofEquiv (β := SSAValue Ty ty ⊕ L ty) (fun | .inl v => .value v | .inr l => .literal l)
    (fun | .value v => .inl v | .literal l => .inr l) (fun r => by cases r <;> rfl)
instance (ty : Ty) : Canonical (SSAAggregate Ty ty) :=
  ofEquiv (β := SSAValue Ty ty ⊕ Place Ty ty) (fun | .inl v => .register v | .inr p => .materialized p)
    (fun | .register v => .inl v | .materialized p => .inr p) (fun a => by cases a <;> rfl)
instance (ty : Ty) : Canonical (SSADest Ty ty) :=
  ofEquiv (β := SSAValue Ty ty ⊕ Place Ty ty) (fun | .inl v => .reg v | .inr p => .place p)
    (fun | .reg v => .inl v | .place p => .inr p) (fun d => by cases d <;> rfl)

/-- Arguments at a known signature: `nil` is `()`, `cons` the pair of the argument and the rest;
the signature is not written. -/
@[reducible] def argsCanonical {R : Ty → Type} [∀ t, Canonical (R t)] : (types : List Ty) → Canonical (Args R types)
  | [] => ofEquiv (β := Unit) (fun () => .nil) (fun _ => ()) (fun a => by cases a; rfl)
  | t :: ts =>
    have := argsCanonical (R := R) ts
    ofEquiv (β := R t × Args R ts) (fun (a, r) => .cons a r) (fun | .cons a r => (a, r))
      (fun a => by cases a; rfl)

instance {R : Ty → Type} [∀ t, Canonical (R t)] (types : List Ty) : Canonical (Args R types) :=
  argsCanonical types

end BIR

instance : Canonical CheckDisposition :=
  ofEnum (·.ctorIdx) [.residual, .discharged] (fun d => by cases d <;> rfl)
instance : Canonical OperationCheck :=
  ofEquiv (β := Nat × TrapKind × CheckDisposition) (fun (d, t, k) => ⟨d, t, k⟩)
    (fun c => (c.discriminator, c.trap, c.disposition)) (fun _ => rfl)
instance : Canonical ReadMode := ofEnum (·.ctorIdx) [.copy, .move] (fun m => by cases m <;> rfl)

instance : Canonical CFGSite :=
  ofEquiv (β := FnId ⊕ (FnId × BlockId × BlockId) ⊕ (FnId × BlockId × BlockId × Nat) ⊕ (FnId × BlockId) ⊕
      (FnId × BlockId × BlockId) ⊕ (FnId × BlockId × BlockId × Nat) ⊕ (FnId × BlockId × BlockId) ⊕
      (FnId × BlockId × BlockId × Nat) ⊕ (FnId × BlockId) ⊕ (FnId × BlockId × Nat × Nat))
    (fun
      | .inl f => .entryPrologue f
      | .inr (.inl (f, s, t)) => .jumpEdge f s t
      | .inr (.inr (.inl (f, s, t, i))) => .jumpArg f s t i
      | .inr (.inr (.inr (.inl (f, s)))) => .branchCond f s
      | .inr (.inr (.inr (.inr (.inl (f, s, t))))) => .branchYes f s t
      | .inr (.inr (.inr (.inr (.inr (.inl (f, s, t, i)))))) => .branchYesArg f s t i
      | .inr (.inr (.inr (.inr (.inr (.inr (.inl (f, s, t))))))) => .branchNo f s t
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (f, s, t, i)))))))) => .branchNoArg f s t i
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (f, s))))))))) => .returnVal f s
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (f, s, i, o))))))))) => .instOperand f s i o)
    (fun
      | .entryPrologue f => .inl f
      | .jumpEdge f s t => .inr (.inl (f, s, t))
      | .jumpArg f s t i => .inr (.inr (.inl (f, s, t, i)))
      | .branchCond f s => .inr (.inr (.inr (.inl (f, s))))
      | .branchYes f s t => .inr (.inr (.inr (.inr (.inl (f, s, t)))))
      | .branchYesArg f s t i => .inr (.inr (.inr (.inr (.inr (.inl (f, s, t, i))))))
      | .branchNo f s t => .inr (.inr (.inr (.inr (.inr (.inr (.inl (f, s, t)))))))
      | .branchNoArg f s t i => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (f, s, t, i))))))))
      | .returnVal f s => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (f, s)))))))))
      | .instOperand f s i o => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (f, s, i, o))))))))))
    (fun s => by cases s <;> rfl)

section BIR

variable {Ty : Type} [Canonical Ty] (lang : LoweringLanguage Ty)
  [∀ o ts t, Canonical (lang.operation o ts t)]

/-- An SSA instruction. A computation writes its operator and signature (the implicit indices)
first, then its destination, annotation, arguments, checks and addresses. -/
instance : Canonical (SSAInst lang) :=
  ofEquiv (β :=
      (Σ k : Operator × List Ty × Ty, SSADest Ty k.2.2 × lang.operation k.1 k.2.1 k.2.2 ×
        Args (SSARead Ty lang.literal) k.2.1 × List OperationCheck × List (Σ t, Place Ty t)) ⊕
      (Σ t : ConcreteSpec.Core.IntTy, SSADest Ty (lang.intTy t) × SSADest Ty lang.bool ×
        SSARead Ty lang.literal (lang.intTy t) × SSARead Ty lang.literal (lang.intTy t)) ⊕
      (Σ ty : Ty, SSAAggregate Ty ty × List (FieldId × Σ t, SSADest Ty t)) ⊕
      (Σ ty : Ty, Place Ty ty × SSARead Ty lang.literal ty) ⊕
      PlaceId ⊕ PlaceId ⊕
      (FnId × Option (Σ t, SSADest Ty t) × List (Σ t, SSARead Ty lang.literal t) × List OperationCheck))
    (fun
      | .inl ⟨(_, _, _), d, op, as, cs, ads⟩ => .op d op as cs ads
      | .inr (.inl ⟨t, d, f, l, r⟩) => .addWithOverflow t d f l r
      | .inr (.inr (.inl ⟨_, s, bs⟩)) => .destructure s bs
      | .inr (.inr (.inr (.inl ⟨_, d, s⟩))) => .assign d s
      | .inr (.inr (.inr (.inr (.inl p)))) => .beginLifetime p
      | .inr (.inr (.inr (.inr (.inr (.inl p))))) => .endLifetime p
      | .inr (.inr (.inr (.inr (.inr (.inr (f, d, as, cs)))))) => .call f d as cs)
    (fun
      | .op (opcode := o) (types := ts) (ty := t) d op as cs ads => .inl ⟨(o, ts, t), d, op, as, cs, ads⟩
      | .addWithOverflow t d f l r => .inr (.inl ⟨t, d, f, l, r⟩)
      | .destructure (ty := ty) s bs => .inr (.inr (.inl ⟨ty, s, bs⟩))
      | .assign (ty := ty) d s => .inr (.inr (.inr (.inl ⟨ty, d, s⟩)))
      | .beginLifetime p => .inr (.inr (.inr (.inr (.inl p))))
      | .endLifetime p => .inr (.inr (.inr (.inr (.inr (.inl p)))))
      | .call f d as cs => .inr (.inr (.inr (.inr (.inr (.inr (f, d, as, cs)))))))
    (fun i => by cases i <;> rfl)

/-- A synthetic instruction: `transfer`, or `load` with its mode, then its type, register and
place. -/
instance : Canonical (SyntheticInst lang) :=
  ofEquiv (β := (List (Σ t, Place Ty t) × List (Σ t, SSARead Ty lang.literal t)) ⊕
      (ReadMode × Σ ty : Ty, SSAValue Ty ty × Place Ty ty))
    (fun | .inl (ds, as) => .transfer ds as | .inr (m, ⟨_, d, s⟩) => .load m d s)
    (fun | .transfer ds as => .inl (ds, as) | .load m (ty := ty) d s => .inr (m, ⟨ty, d, s⟩))
    (fun i => by cases i <;> rfl)

end BIR

instance {I S : Type} [Canonical I] [Canonical S] : Canonical (RegOp I S) :=
  ofEquiv (β := (Origin × I) ⊕ (CFGSite × S)) (fun | .inl (o, i) => .located o i | .inr (s, i) => .synthetic s i)
    (fun | .located o i => .inl (o, i) | .synthetic s i => .inr (s, i)) (fun o => by cases o <;> rfl)

instance {A : Type} [Canonical A] : Canonical (CFGEdge A) :=
  ofEquiv (β := BlockId × List A) (fun (t, as) => ⟨t, as⟩) (fun e => (e.target, e.arguments)) (fun _ => rfl)

instance {A C : Type} [Canonical A] [Canonical C] : Canonical (BIRTerm A C) :=
  ofEquiv (β := CFGEdge A ⊕ (C × CFGEdge A × CFGEdge A) ⊕ Option A ⊕ TrapIndex)
    (fun | .inl e => .jump e | .inr (.inl (c, y, n)) => .branch c y n | .inr (.inr (.inl v)) => .ret v
         | .inr (.inr (.inr t)) => .trap t)
    (fun | .jump e => .inl e | .branch c y n => .inr (.inl (c, y, n)) | .ret v => .inr (.inr (.inl v))
         | .trap t => .inr (.inr (.inr t)))
    (fun t => by cases t <;> rfl)

instance {P I T : Type} [Canonical P] [Canonical I] [Canonical T] : Canonical (Block P I T) :=
  ofEquiv (β := BlockId × List P × List I × T × List Origin) (fun (i, p, b, e, o) => ⟨i, p, b, e, o⟩)
    (fun b => (b.id, b.params, b.body, b.ending, b.boundaryOrigins)) (fun _ => rfl)

instance {P I T : Type} [Canonical P] [Canonical I] [Canonical T] : Canonical (CFG P I T) :=
  ofEquiv (β := BlockId × Array (Block P I T)) (fun (e, b) => ⟨e, b⟩) (fun g => (g.entry, g.blocks))
    (fun _ => rfl)

instance {Ty : Type} [Canonical Ty] : Canonical (FunctionSignature Ty) :=
  ofEquiv (β := List Ty × Option Ty) (fun (p, r) => ⟨p, r⟩) (fun s => (s.parameters, s.result)) (fun _ => rfl)

/-- A BIR carrier at any profile (the profile is not written: a certificate records it). Its
fields in order: project, entry, signatures, functions (locals and graph), layouts, trap table,
mutable locals, declarations. -/
@[reducible] def birCanonical {Ty : Type} [Canonical Ty] (lang : LoweringLanguage Ty)
    [∀ o ts t, Canonical (lang.operation o ts t)] (profile : Profile) : Canonical (BIR lang profile) :=
  ofEquiv (β := Project × FnId × AList FnId (FunctionSignature Ty) ×
      AList FnId (LocalTypes Ty × BIRGraph lang) × AList FnId (AList PlaceId Layout) × TrapTable ×
      AList FnId (List PlaceId) × Declarations)
    (fun (p, e, s, f, l, t, m, d) => ⟨p, e, s, f, l, t, m, d⟩)
    (fun b => (b.project, b.entry, b.signatures, b.functions, b.layouts, b.sites, b.mutableLocals,
      b.declarations))
    (fun _ => rfl)

/-- A slice's type vocabulary is `EarlyTy`. -/
instance (slice : Slice) : Canonical (sliceLanguage slice).operands.Ty := inferInstanceAs (Canonical EarlyTy)

/-- The operation annotations of a slice's lowering language are `Unit`. -/
instance (slice : Slice) (o : Operator) (ts t : _) :
    Canonical ((sliceLoweringLanguage slice).operation o ts t) :=
  inferInstanceAs (Canonical Unit)

instance (slice : Slice) (profile : Profile) :
    Canonical (BIR (sliceLoweringLanguage slice) profile) :=
  birCanonical (sliceLoweringLanguage slice) profile

/-- The BIR codec of a slice's lowering language, at every profile. -/
abbrev bir (slice : Slice) (profile : Profile) : Wire.Codec (BIR (sliceLoweringLanguage slice) profile) :=
  codec _

/-! ## The SSA carrier

The carrier `buildSSA` hands off and the SSA passes hand on, written by the same rule, so that a
Slice 1 SSA-pass payload (`Driver.Slice1.SSAPassPayload`) names its two carriers by the digests of
their canonical encodings (`Evidence.DigestDomain.ssa`). -/

instance {A C : Type} [Canonical A] [Canonical C] : Canonical (Terminator A C) :=
  ofEquiv (β := CFGEdge A ⊕ (C × CFGEdge A × CFGEdge A) ⊕ Option A ⊕ (TrapKind × Origin) ⊕ Unit)
    (fun | .inl e => .jump e | .inr (.inl (c, y, n)) => .branch c y n | .inr (.inr (.inl v)) => .ret v
         | .inr (.inr (.inr (.inl (k, o)))) => .trap k o | .inr (.inr (.inr (.inr ()))) => .invalid)
    (fun | .jump e => .inl e | .branch c y n => .inr (.inl (c, y, n)) | .ret v => .inr (.inr (.inl v))
         | .trap k o => .inr (.inr (.inr (.inl (k, o)))) | .invalid => .inr (.inr (.inr (.inr ()))))
    (fun t => by cases t <;> rfl)

/-- An SSA carrier at any profile (the profile is not written). Its fields in order: project,
entry, signatures, functions (locals and graph), layouts, mutable locals, declarations. -/
@[reducible] def ssaCanonical {Ty : Type} [Canonical Ty] (lang : LoweringLanguage Ty)
    [∀ o ts t, Canonical (lang.operation o ts t)] (profile : Profile) : Canonical (SSA lang profile) :=
  ofEquiv (β := Project × FnId × AList FnId (FunctionSignature Ty) ×
      AList FnId (LocalTypes Ty × SSAGraph lang) × AList FnId (AList PlaceId Layout) ×
      AList FnId (List PlaceId) × Declarations)
    (fun (p, e, s, f, l, m, d) => ⟨p, e, s, f, l, m, d⟩)
    (fun c => (c.project, c.entry, c.signatures, c.functions, c.layouts, c.mutableLocals,
      c.declarations))
    (fun _ => rfl)

instance (slice : Slice) (profile : Profile) :
    Canonical (SSA (sliceLoweringLanguage slice) profile) :=
  ssaCanonical (sliceLoweringLanguage slice) profile

/-- The SSA carrier codec of a slice's lowering language, at every profile. -/
abbrev ssa (slice : Slice) (profile : Profile) : Wire.Codec (SSA (sliceLoweringLanguage slice) profile) :=
  codec _

/-! ## The LCB source function and job -/

section LCB

open LeanCompilerBackend LeanCompilerBackend.Verified

instance : Canonical Width := ofEnum (·.ctorIdx) [.word, .long] (fun w => by cases w <;> rfl)
instance : Canonical Source.Value :=
  ofEquiv (β := BitVec 32 ⊕ BitVec 64) (fun | .inl b => .word b | .inr b => .long b)
    (fun | .word b => .inl b | .long b => .inr b) (fun v => by cases v <;> rfl)
instance : Canonical Source.Binary :=
  ofEnum (·.ctorIdx) [.add, .sub, .mul, .andBits, .orBits, .xorBits, .shiftLeft, .logicalRight,
    .arithmeticRight, .mulHighUnsigned, .mulHighSigned] (fun o => by cases o <;> rfl)
instance : Canonical Source.Division :=
  ofEnum (·.ctorIdx) [.unsignedDiv, .unsignedRem, .signedDiv, .signedRem] (fun o => by cases o <;> rfl)
instance : Canonical Source.Comparison :=
  ofEnum (·.ctorIdx) [.eq, .unsignedLT, .unsignedLE, .signedLT, .signedLE] (fun o => by cases o <;> rfl)
instance : Canonical Source.Operand :=
  ofEquiv (β := Nat ⊕ Source.Value) (fun | .inl i => .local i | .inr v => .literal v)
    (fun | .local i => .inl i | .literal v => .inr v) (fun o => by cases o <;> rfl)
instance : Canonical Source.Operation :=
  ofEquiv (β := Source.Operand ⊕ (Source.Binary × Source.Operand × Source.Operand) ⊕
      (Source.Comparison × Width × Source.Operand × Source.Operand) ⊕
      (Source.Division × Source.Operand × Source.Operand))
    (fun | .inl v => .copy v | .inr (.inl (o, l, r)) => .binary o l r
         | .inr (.inr (.inl (o, w, l, r))) => .compare o w l r | .inr (.inr (.inr (o, l, r))) => .divide o l r)
    (fun | .copy v => .inl v | .binary o l r => .inr (.inl (o, l, r))
         | .compare o w l r => .inr (.inr (.inl (o, w, l, r))) | .divide o l r => .inr (.inr (.inr (o, l, r))))
    (fun o => by cases o <;> rfl)
instance : Canonical Source.Instruction :=
  ofEquiv (β := Nat × Width × Source.Operation) (fun (d, w, o) => ⟨d, w, o⟩)
    (fun i => (i.destination, i.width, i.operation)) (fun _ => rfl)
instance : Canonical Source.Phi :=
  ofEquiv (β := Nat × Width × Array (Nat × Source.Operand)) (fun (d, w, i) => ⟨d, w, i⟩)
    (fun p => (p.destination, p.width, p.incoming)) (fun _ => rfl)
instance : Canonical Source.Terminator :=
  ofEquiv (β := Source.Operand ⊕ Nat ⊕ (Source.Operand × Nat × Nat))
    (fun | .inl v => .ret v | .inr (.inl t) => .jump t | .inr (.inr (c, y, n)) => .branch c y n)
    (fun | .ret v => .inl v | .jump t => .inr (.inl t) | .branch c y n => .inr (.inr (c, y, n)))
    (fun t => by cases t <;> rfl)
instance : Canonical Source.Block :=
  ofEquiv (β := Array Source.Phi × Array Source.Instruction × Source.Terminator) (fun (p, i, t) => ⟨p, i, t⟩)
    (fun b => (b.phis, b.instructions, b.terminator)) (fun _ => rfl)
instance : Canonical Source.Function :=
  ofEquiv (β := Width × Array Width × Array Width × Array Source.Block) (fun (r, p, v, b) => ⟨r, p, v, b⟩)
    (fun f => (f.resultWidth, f.parameters, f.valueWidths, f.blocks)) (fun _ => rfl)

instance : Canonical Symbol :=
  ofEquiv (β := String × String × Bool) (fun (ns, n, e) => ⟨ns, n, e⟩)
    (fun s => (s.namespaceName, s.name, s.exported)) (fun _ => rfl)
instance : Canonical AbiPlan :=
  ofEquiv (β := Nat × String × Array (Width × Nat) × (Width × Nat) × Nat × Nat × Nat × Array Nat ×
      Array Nat × Bool × Bool × Bool × Bool)
    (fun (v, p, ps, r, a, i, o, c, k, w, z, f, s) => ⟨v, p, ps, r, a, i, o, c, k, w, z, f, s⟩)
    (fun a => (a.version, a.profile, a.parameters, a.result, a.stackAlignment, a.incomingStackBytes,
      a.outgoingStackBytes, a.clobbered, a.preserved, a.wordInputHighBitsUnconstrained,
      a.wordResultHighBitsZero, a.writesFlags, a.restoresSP))
    (fun _ => rfl)
instance : Canonical FrameLayout :=
  ofEquiv (β := Nat × Array Nat × Array Nat × Nat) (fun (v, o, s, b) => ⟨v, o, s, b⟩)
    (fun l => (l.version, l.valueOffsets, l.stageOffsets, l.frameBytes)) (fun _ => rfl)
instance : Canonical CodeInput :=
  ofEquiv (β := Nat × String × String × String × String × String × String × Symbol × Source.Function ×
      AbiPlan × FrameLayout × Array String × Array String)
    (fun (v, ss, ts, t, p, r, b, s, f, a, l, i, c) => ⟨v, ss, ts, t, p, r, b, s, f, a, l, i, c⟩)
    (fun c => (c.version, c.sourceSemantics, c.targetSemantics, c.target, c.pipeline, c.compilerRevision,
      c.compilerBuild, c.symbol, c.body, c.abi, c.layout, c.imports, c.consumedFacts))
    (fun _ => rfl)
instance : Canonical EvidenceRequest :=
  ofEnum (·.ctorIdx) [.none, .kernelTypedAssembly, .nativeBinary] (fun r => by cases r <;> rfl)
instance : Canonical ProofProfile :=
  ofEquiv (β := String × String × Array String) (fun (l, v, a) => ⟨l, v, a⟩)
    (fun p => (p.libraryIdentity, p.leanVersion, p.allowedAxioms)) (fun _ => rfl)
instance : Canonical DebugOrigin :=
  ofEquiv (β := Nat × Nat × Nat × Nat × Nat × Nat) (fun (b, k, i, s, l, c) => ⟨b, k, i, s, l, c⟩)
    (fun o => (o.block, o.kind, o.index, o.source, o.line, o.column)) (fun _ => rfl)
instance : Canonical DebugSource :=
  ofEquiv (β := Nat × String × String) (fun (i, p, c) => ⟨i, p, c⟩)
    (fun s => (s.id, s.logicalPath, s.contentIdentity)) (fun _ => rfl)
instance : Canonical DebugInput :=
  ofEquiv (β := Array DebugSource × Array DebugOrigin) (fun (s, o) => ⟨s, o⟩) (fun d => (d.sources, d.origins))
    (fun _ => rfl)
instance : Canonical FunctionJob :=
  ofEquiv (β := CodeInput × DebugInput × EvidenceRequest × ProofProfile) (fun (c, d, r, p) => ⟨c, d, r, p⟩)
    (fun j => (j.code, j.debug, j.requested, j.proof)) (fun _ => rfl)

/-- The LCB source function's codec. -/
abbrev lcbFunction : Wire.Codec Source.Function := codec _

/-- The LCB job's codec. -/
abbrev lcbJob : Wire.Codec FunctionJob := codec _

/-- An LCB input: the source function, the additional jobs, the trap table and the runtime input
bytes. -/
instance (profile : Profile) : Canonical (LCBInput profile) :=
  ofEquiv (β := Source.Function × AList FnId FunctionJob × TrapTable × ByteArray) (fun (b, j, s, r) => ⟨b, j, s, r⟩)
    (fun i => (i.body, i.additionalJobs, i.sites, i.runtimeInput)) (fun _ => rfl)

end LCB

/-! ## The LLVM modules -/

section LLVM

open Concrete.Backend.LLVM

instance : Canonical Immediate := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.value) (fun _ => rfl)
instance : Canonical Arithmetic := ofEnum (·.ctorIdx) [.add, .sub, .mul] (fun o => by cases o <;> rfl)
instance : Canonical Conversion := ofEnum (·.ctorIdx) [.trunc, .sext, .zext] (fun o => by cases o <;> rfl)
instance : Canonical Backend.LLVM.Comparison := ofEnum (·.ctorIdx) [.eq, .sle, .ult] (fun o => by cases o <;> rfl)
instance : Canonical Backend.LLVM.Width := ofEnum (·.ctorIdx) [.u8, .u16, .u32, .u64] (fun w => by cases w <;> rfl)
instance : Canonical TypeCode :=
  ofEquiv (β := Backend.LLVM.Width ⊕ Unit ⊕ Unit ⊕ Unit ⊕ Backend.LLVM.Width)
    (fun | .inl w => .integer w | .inr (.inl ()) => .flag | .inr (.inr (.inl ())) => .ptr
         | .inr (.inr (.inr (.inl ()))) => .void | .inr (.inr (.inr (.inr w))) => .overflowPair w)
    (fun | .integer w => .inl w | .flag => .inr (.inl ()) | .ptr => .inr (.inr (.inl ()))
         | .void => .inr (.inr (.inr (.inl ()))) | .overflowPair w => .inr (.inr (.inr (.inr w))))
    (fun t => by cases t <;> rfl)
instance : Canonical Global :=
  ofEquiv (β := Nat ⊕ Nat ⊕ (Arithmetic × ConcreteSpec.Core.IntTy))
    (fun | .inl k => [.body, .main, .writeAll, .write, .exit, .abort, .bad][k]?.getD .bad
         | .inr (.inl i) => .site i | .inr (.inr (o, t)) => .overflow o t)
    (fun | .body => .inl 0 | .main => .inl 1 | .writeAll => .inl 2 | .write => .inl 3 | .exit => .inl 4
         | .abort => .inl 5 | .bad => .inl 6 | .site i => .inr (.inl i) | .overflow o t => .inr (.inr (o, t)))
    (fun g => by cases g <;> rfl)
instance : Canonical Label :=
  ofEquiv (β := Nat ⊕ Nat ⊕ Nat)
    (fun | .inl i => .block i | .inr (.inl i) => .trapSite i
         | .inr (.inr k) => [.entry, .loop, .out, .wr, .more, .exit, .trap, .bad][k]?.getD .bad)
    (fun | .block i => .inl i | .trapSite i => .inr (.inl i) | .entry => .inr (.inr 0) | .loop => .inr (.inr 1)
         | .out => .inr (.inr 2) | .wr => .inr (.inr 3) | .more => .inr (.inr 4) | .exit => .inr (.inr 5)
         | .trap => .inr (.inr 6) | .bad => .inr (.inr 7))
    (fun l => by cases l <;> rfl)
instance : Canonical Local :=
  ofEquiv (β := Nat ⊕ Nat ⊕ Nat ⊕ Nat)
    (fun | .inl i => .register i | .inr (.inl i) => .overflow i | .inr (.inr (.inl b)) => .result b
         | .inr (.inr (.inr k)) =>
           [.p, .n, .pp, .np, .nn, .rest, .done, .k, .bad, .w, .ok, .i][k]?.getD .bad)
    (fun | .register i => .inl i | .overflow i => .inr (.inl i) | .result b => .inr (.inr (.inl b))
         | .p => .inr (.inr (.inr 0)) | .n => .inr (.inr (.inr 1)) | .pp => .inr (.inr (.inr 2))
         | .np => .inr (.inr (.inr 3)) | .nn => .inr (.inr (.inr 4)) | .rest => .inr (.inr (.inr 5))
         | .done => .inr (.inr (.inr 6)) | .k => .inr (.inr (.inr 7)) | .bad => .inr (.inr (.inr 8))
         | .w => .inr (.inr (.inr 9)) | .ok => .inr (.inr (.inr 10)) | .i => .inr (.inr (.inr 11)))
    (fun l => by cases l <;> rfl)
instance : Canonical Argument :=
  ofEquiv (β := Local ⊕ Global ⊕ Immediate)
    (fun | .inl l => .local l | .inr (.inl g) => .global g | .inr (.inr i) => .immediate i)
    (fun | .local l => .inl l | .global g => .inr (.inl g) | .immediate i => .inr (.inr i))
    (fun a => by cases a <;> rfl)
instance : Canonical Backend.LLVM.Instruction :=
  ofEquiv (β := (Local × Arithmetic × TypeCode × Argument × Argument) ⊕
      (Local × Conversion × TypedArgument × TypeCode) ⊕
      (Option Local × TypeCode × Global × List TypedArgument) ⊕
      (Local × TypeCode × Local × Nat) ⊕
      (Local × TypeCode × List (Argument × Label)) ⊕
      (Local × Backend.LLVM.Comparison × TypeCode × Argument × Argument) ⊕
      (Local × TypeCode × TypedArgument × TypedArgument))
    (fun | .inl (d, o, t, l, r) => .bin d o t l r
         | .inr (.inl (d, o, s, t)) => .convert d o s t
         | .inr (.inr (.inl (d, r, f, a))) => .call d r f a
         | .inr (.inr (.inr (.inl (d, t, a, i)))) => .extract d t a i
         | .inr (.inr (.inr (.inr (.inl (d, t, a))))) => .phi d t a
         | .inr (.inr (.inr (.inr (.inr (.inl (d, o, t, l, r)))))) => .compare d o t l r
         | .inr (.inr (.inr (.inr (.inr (.inr (d, e, b, o)))))) => .gep d e b o)
    (fun | .bin d o t l r => .inl (d, o, t, l, r)
         | .convert d o s t => .inr (.inl (d, o, s, t))
         | .call d r f a => .inr (.inr (.inl (d, r, f, a)))
         | .extract d t a i => .inr (.inr (.inr (.inl (d, t, a, i))))
         | .phi d t a => .inr (.inr (.inr (.inr (.inl (d, t, a)))))
         | .compare d o t l r => .inr (.inr (.inr (.inr (.inr (.inl (d, o, t, l, r))))))
         | .gep d e b o => .inr (.inr (.inr (.inr (.inr (.inr (d, e, b, o)))))))
    (fun i => by cases i <;> rfl)
instance : Canonical Backend.LLVM.Terminator :=
  ofEquiv (β := TypedArgument ⊕ Unit ⊕ Label ⊕ (Local × Label × Label) ⊕
      (Backend.LLVM.Width × Local × Label × List (Immediate × Label)) ⊕ Unit)
    (fun | .inl a => .ret a | .inr (.inl ()) => .retVoid | .inr (.inr (.inl l)) => .branch l
         | .inr (.inr (.inr (.inl (f, y, n)))) => .cond f y n
         | .inr (.inr (.inr (.inr (.inl (w, v, f, c))))) => .switch w v f c
         | .inr (.inr (.inr (.inr (.inr ())))) => .unreachable)
    (fun | .ret a => .inl a | .retVoid => .inr (.inl ()) | .branch l => .inr (.inr (.inl l))
         | .cond f y n => .inr (.inr (.inr (.inl (f, y, n))))
         | .switch w v f c => .inr (.inr (.inr (.inr (.inl (w, v, f, c)))))
         | .unreachable => .inr (.inr (.inr (.inr (.inr ())))))
    (fun t => by cases t <;> rfl)
instance : Canonical Item :=
  ofEquiv (β := (TypeCode × Global × List TypeCode) ⊕ (Bool × TypeCode × Global × List (TypeCode × Local)) ⊕
      (Global × ByteArray) ⊕ Label ⊕ Backend.LLVM.Instruction ⊕ Backend.LLVM.Terminator ⊕ Unit ⊕ Unit)
    (fun | .inl (r, f, a) => .declare r f a
         | .inr (.inl (i, r, f, a)) => .define i r f a
         | .inr (.inr (.inl (n, b))) => .constant n b
         | .inr (.inr (.inr (.inl l))) => .label l
         | .inr (.inr (.inr (.inr (.inl i)))) => .instruction i
         | .inr (.inr (.inr (.inr (.inr (.inl t))))) => .terminator t
         | .inr (.inr (.inr (.inr (.inr (.inr (.inl ())))))) => .endFunction
         | .inr (.inr (.inr (.inr (.inr (.inr (.inr ())))))) => .blank)
    (fun | .declare r f a => .inl (r, f, a)
         | .define i r f a => .inr (.inl (i, r, f, a))
         | .constant n b => .inr (.inr (.inl (n, b)))
         | .label l => .inr (.inr (.inr (.inl l)))
         | .instruction i => .inr (.inr (.inr (.inr (.inl i))))
         | .terminator t => .inr (.inr (.inr (.inr (.inr (.inl t)))))
         | .endFunction => .inr (.inr (.inr (.inr (.inr (.inr (.inl ()))))))
         | .blank => .inr (.inr (.inr (.inr (.inr (.inr (.inr ())))))))
    (fun i => by cases i <;> rfl)

instance : Canonical LLVMModule := ofEquiv (β := List Item) (fun i => ⟨i⟩) (·.items) (fun _ => rfl)

/-- An LLVM input: the component and launcher modules, then the trap table. -/
instance (profile : Profile) : Canonical (LLVMInput profile) :=
  ofEquiv (β := LLVMModule × LLVMModule × TrapTable) (fun (c, l, s) => ⟨c, l, s⟩)
    (fun i => (i.component, i.launcher, i.sites)) (fun _ => rfl)

end LLVM

end Concrete.Evidence.Carriers
