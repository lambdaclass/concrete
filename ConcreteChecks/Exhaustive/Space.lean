import ConcreteChecks.Exhaustive.Grammar

/-!
# The two spaces the exhaustive harness runs

* `grammar tokens`: every program tree of the slice-0 grammar with at most `tokens` tokens whose
  names and literals are representatives (`Grammar.slice0Alphabet`), family `E`. Its exact content
  is a theorem (`Grammar.enumeration_correct`, for any alphabet that repeats no entry and is readable,
  which `slice0Alphabet` is; `Grammar.grammar_cases` for the cases below). It is not every program: a
  program with another name or literal is not in it.
* `families atoms`: the four hand-chosen families of `Programs.lean` (`A`, `G`, `S`, `T`). No
  theorem describes them. They hold what the grammar space does not: token sequences the grammar
  does not derive, and, beyond a feasible `tokens`, programs with two bindings.
-/

namespace Exhaustive

/-- A space and its bound. -/
inductive Space where
  | grammar (tokens : Nat)
  | families (atoms : Nat)
  deriving BEq

/-- As in a log's header and on the command line. -/
def Space.render : Space → String
  | .grammar n => s!"tokens={n}"
  | .families n => s!"atoms={n}"

def Space.parse? (text : String) : Option Space :=
  match text.splitOn "=" with
  | ["tokens", n] => n.toNat?.map .grammar
  | ["atoms", n] => n.toNat?.map .families
  | _ => none

/-- The families of the space, in the order of its ids. -/
def Space.familyNames : Space → List Char
  | .grammar _ => ['E']
  | .families _ => ['A', 'G', 'S', 'T']

def Space.programs : Space → Array Program
  | .grammar n => ((Grammar.slice0Alphabet.programs n).map Grammar.Program.spelled).toArray
  | .families n => Exhaustive.programs n

/-- Every case of a space, in id order: every program on the checked route, then every program on
the unchecked route. -/
def Space.cases (space : Space) : Array Case :=
  let ps := space.programs
  ps.map (⟨.checked, ·⟩) ++ ps.map (⟨.unchecked, ·⟩)

-- The count of the pull requests' run, evaluated (a test): 362 programs on each route.
#guard (Space.grammar 14).cases.size == 724

end Exhaustive
