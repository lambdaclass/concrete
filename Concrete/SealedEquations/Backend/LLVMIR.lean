import Concrete.Backend.LLVMIR

/-! # Equation-lemma owner for the sealed `Concrete/Backend/LLVMIR.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `Concrete/Backend/LLVMIR.lean`, this module realizes the ones other modules use,
and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `Concrete.Backend.LLVMIR`. It also imports the owners of its definer's sealed imports, so
the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `Concrete.Backend.LLVMIR`, once, so every importer shares one
-- realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Immediate.natural.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Immediate.token.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Immediate.value.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Item.pieces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Opening.char.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Piece.render.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Separator.char.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Width.bits.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.Width.ofCore.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.decimal.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.instBEqGlobal.beq._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.render.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVM.renderPieces.eq_1
