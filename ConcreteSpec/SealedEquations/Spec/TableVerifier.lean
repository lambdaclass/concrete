import ConcreteSpec.Spec.TableVerifier
import ConcreteSpec.SealedEquations.Spec.VerifyMachine

/-! # Equation-lemma owner for the sealed `ConcreteSpec/Spec/TableVerifier.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `ConcreteSpec/Spec/TableVerifier.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `ConcreteSpec.Spec.TableVerifier`. It also imports the owners of its definer's sealed
imports, so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `ConcreteSpec.Spec.TableVerifier`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Clause.closedTest.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Clause.justification.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Compiled.accepts.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Fact.Meaning.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Fact.address.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Fact.valid.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.PredictsAt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.cell.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.cellChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.descentChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.factAddresses.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.firstNt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.follow.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.height.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.isFact.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.ntBase.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.nullNt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.prediction.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.prefixNull.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.productive.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.rank.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.rowRules.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.scratch.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.suffixFirst.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.suffixNull.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.suffixProductive.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Layout.symbolRules.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.ProductiveSeq.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.RawGrammar.budget.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.RawGrammar.columns.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.RawGrammar.layout.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.RawGrammar.positions.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.RawGrammar.rows.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.RawGrammar.valid.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Rule.map.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.all.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.any.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.code.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.code.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.eval.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.eval.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.implies.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.inBounds.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.inBounds.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.positive.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.width.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.Test.width.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.ValidCertificate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.checks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.clausesInBounds.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.compileTableVerifier.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.compileTests.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.decodeCells.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.decodeRank.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.emitChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.factChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.grammarClauses.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.grammarRules.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.groupByAddress.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.indexRows.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.indexRows.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.positionParts.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.positionParts.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.predictionChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.representable.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.GrammarVerification.totalWidth.eq_1
