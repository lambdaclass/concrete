/-!
# The independent semantics' grammar of slices 0–11

The production table `Slice0.lean` uses to decide derivability "in any slice" [RP item 3, UNS].
It is Lean source, written for this semantics; no part of it is read from a file or generated,
so the build tracks it like any other source and nothing the existing specification produces
reaches it. The format is that of `docs/grammar/slices-0-11.grammar` ("Each section replaces all
preceding rules with the same left-hand side and otherwise adds rules. An empty right-hand side
means epsilon.", `docs/grammar/README.md`): a section header `[k]`, then `Lhs = symbols`, with
`@Name` a nonterminal and any other word a terminal; `#` starts a comment line.

## Sources, by section

* `[0]`: the slice-0 grammar the owner approved on 2026-11-25 (decisions.md:1329-1334; owner
  at :1349, "grammar okay yes"):
  `program := fn NAME ( ) -> u8 { body }`,
  `body := let NAME : u8 = expr ; body | return expr ; body | (nothing)`,
  `expr := atom more`, `more := + atom more | (nothing)`, `atom := INTEGER | NAME | ( expr )`.
  `NAME` is written `IDENT`, and `more` is named `SumTail` as the slice-1 ruling names it
  (decisions.md:1541-1544).
* `[1]`: the slice-1 grammar of decisions.md:1447-1455:
  `program := decls fn NAME ( ) -> u8 { body }`, `decls := struct NAME { } decls | (nothing)`,
  `body := let NAME letTail = expr ; body | return expr ; body | NAME ( ) ; body | (nothing)`,
  `letTail := : TYPE | { }`, `TYPE := u8 | NAME`, `expr := atom more`,
  `more := + atom more | (nothing)`, `atom := INTEGER | NAME nameTail | ( expr ) | move NAME`,
  `nameTail := { } | (nothing)`; with the rulings of decisions.md:1528-1547 that complete its
  approval: the typed wildcard let `LetHead = WILDCARD : @Type`, the `WILDCARD` token, and the
  refactors `Structs` (for `decls`), `ReturnType = u8`, `LetHead = IDENT @LetTail`, and
  `Product`/`ProductTail`/`SumTail` with an epsilon-only `ProductTail`. The refactored names are
  used because sections `[2]`–`[11]` are written over them.
* `[2]`–`[11]`: the R-0728 compatibility draft of later slices,
  `docs/grammar/slices-0-11.grammar` lines 51-770 at commit c9a7fc430 (hand-written there; only
  that file's sections 0 and 1 are generated, from `ConcreteSpec.GrammarData`, and they are not
  used here). Its rules are transcribed verbatim except for the two edits below, each marked
  `EDIT` in the text; its comment lines are kept, one reworded ("Calls admit" as "Calls accept":
  the trust gate bans the word `admit` in sources, string literals included). The draft is the
  only record of the later slices' productions (`docs/grammar/README.md`, "Production
  provenance"); where it conflicts with a decided record, the record wins.

## Edits to the draft

1. **Primitive (decisions.md:1256-1274, "First slice for function result types";
   TOKEN-BALLOT reservation table).** The draft groups `i8`…`u64`, `bool`, `Unit` and `char`
   under one terminal `PRIMITIVE` and leaves their first slices to a separate catalog. Here each
   keyword is its own terminal, and the nonterminal `@Primitive` admits it from its first local
   annotation: the integer widths at slice 2, `bool` and `Unit` at slice 3, `char` at slice 11.
   Every draft `PRIMITIVE` is `@Primitive`.
2. **ReturnValue (decisions.md:1249).** The decided freeze table classifies `return ; }` as
   "no slice admits" (`Slice0Rules.Parsed@1` at `;`). The slice-6 draft's empty alternative
   `ReturnValue =` (the optional return payload, which `docs/grammar/README.md` lists as part of
   the proposed slice-6 delta still to be settled at slice approval) contradicts that row and is
   dropped.
-/

namespace ConcreteChecks.IndependentSpec.Grammar

/-- The production table of slices 0–11 (module docs). -/
def text : String := r#"
[0]
Program = fn IDENT ( ) -> u8 { @Body }
Body = let IDENT : u8 = @Expr ; @Body
Body = return @Expr ; @Body
Body =
Expr = @Atom @SumTail
SumTail = + @Atom @SumTail
SumTail =
Atom = INTEGER
Atom = IDENT
Atom = ( @Expr )

[1]
Program = @Structs fn IDENT ( ) -> @ReturnType { @Body }
Structs = struct IDENT { } @Structs
Structs =
ReturnType = u8
Body = let @LetHead = @Expr ; @Body
Body = return @Expr ; @Body
Body = IDENT ( ) ; @Body
Body =
LetHead = IDENT @LetTail
LetHead = WILDCARD : @Type
LetTail = : @Type
LetTail = { }
Type = u8
Type = IDENT
Expr = @Product @SumTail
SumTail = + @Product @SumTail
SumTail =
Product = @Atom @ProductTail
ProductTail =
Atom = INTEGER
Atom = IDENT @NameTail
Atom = ( @Expr )
Atom = move IDENT
NameTail = { }
NameTail =

[2]
# EDIT (Primitive): first local annotation of the integer widths, decisions.md:1268-1274.
Primitive = i8
Primitive = i16
Primitive = i32
Primitive = i64
Primitive = u16
Primitive = u32
Primitive = u64
Block = { @Body }
Expr = @BitOr
BitOr = @BitXor @OrBits
OrBits = | @BitXor @OrBits
OrBits =
BitXor = @BitAnd @XorBits
XorBits = ^ @BitAnd @XorBits
XorBits =
BitAnd = @Shift @AndBits
AndBits = & @Shift @AndBits
AndBits =
Shift = @Sum @ShiftTail
ShiftTail = << @Sum @ShiftTail
ShiftTail = >> @Sum @ShiftTail
ShiftTail =
Sum = @Product @SumTail
SumTail = + @Product @SumTail
SumTail = - @Product @SumTail
SumTail =
Product = @Unary @ProductTail
ProductTail = * @Unary @ProductTail
ProductTail = / @Unary @ProductTail
ProductTail = % @Unary @ProductTail
ProductTail =
Unary = - @Unary
Unary = ~ @Unary
Unary = @Atom
Type = u8
Type = IDENT
# EDIT (Primitive): each primitive keyword is its own terminal; @Primitive admits it from its first slice.
Type = @Primitive
Atom = INTEGER
Atom = BYTE
Atom = IDENT @NameTail
Atom = ( @Expr )
Atom = move IDENT
NameTail = @NameCall
NameTail = @NameLiteral
NameTail =
NameCall = ( @CallArgs )
NameLiteral = { }
# Intrinsics lex as names. The checker validates the marker and arity against the parsed callee.
TargetArgument = type : @Type
CallArgs = @TargetArgument , @Expr @SecondArg
CallArgs = @Expr @SecondArg
CallArgs =
SecondArg = , @Expr
SecondArg =

[3]
# EDIT (Primitive): bool and Unit join at slice 3, decisions.md:1268-1274.
Primitive = i8
Primitive = i16
Primitive = i32
Primitive = i64
Primitive = u16
Primitive = u32
Primitive = u64
Primitive = bool
Primitive = Unit
Body = let @LetHead = @Expr ; @Body
Body = return @Expr ; @Body
Body = @BodyExpr @ExprEnd
Body = @NamedBody
Body = @BlockItem
Body =
LetHead = IDENT @LetTail
LetHead = mut IDENT : @Type
LetHead = WILDCARD : @Type
ExprEnd = ; @Body
ExprEnd =
Expr = @LogicOr
LogicOr = @LogicAnd @LogicOrTail
LogicOrTail = || @LogicAnd @LogicOrTail
LogicOrTail =
LogicAnd = @Equality @LogicAndTail
LogicAndTail = && @Equality @LogicAndTail
LogicAndTail =
Equality = @Compare @EqualityTail
EqualityTail = == @Compare
EqualityTail = != @Compare
EqualityTail =
Compare = @BitOr @CompareTail
CompareTail = @CompareOp @BitOr
CompareTail =
CompareOp = <
CompareOp = <=
CompareOp = >
CompareOp = >=
Unary = - @Unary
Unary = ! @Unary
Unary = ~ @Unary
Unary = @Atom
Atom = @CommonAtom
Atom = @BlockExpr
Atom = IDENT @NameTail
CommonAtom = INTEGER
CommonAtom = BYTE
CommonAtom = true
CommonAtom = false
CommonAtom = move IDENT
CommonAtom = @GroupAtom
GroupAtom = ( @Group )
NamedBody = IDENT @BodyNameTail
BodyNameTail = @NameCall @ExprContinuation @ExprEnd
BodyNameTail = @NameLiteral @ExprContinuation @ExprEnd
BodyNameTail = @PlaceTail
PlaceTail = = @Expr ; @Body
PlaceTail = @ExprContinuation @ExprEnd
BlockExpr = if @Head @Block else @ValueElse
BlockItem = @BlockStmt @Body
BlockStmt = if @Head @Block @StmtElse
Group = @Expr
Group =
ValueElse = @Block
ValueElse = if @Head @Block else @ValueElse
StmtElse = else @StmtElseBody
StmtElse =
StmtElseBody = @Block
StmtElseBody = if @Head @Block @StmtElse
# A depth-zero head keeps the block opener available. Grouping re-enters Expr.
Head = @HeadExpr
HeadAtom = @CommonAtom
HeadAtom = @BlockExpr
HeadAtom = IDENT @HeadNameTail
HeadNameTail = @NameCall
HeadNameTail =
# Every ungrouped operand in a head keeps the following block opener available.
HeadExpr = @HeadLogicOr
HeadLogicOr = @HeadLogicAnd @HeadLogicOrTail
HeadLogicOrTail = || @HeadLogicAnd @HeadLogicOrTail
HeadLogicOrTail =
HeadLogicAnd = @HeadEquality @HeadLogicAndTail
HeadLogicAndTail = && @HeadEquality @HeadLogicAndTail
HeadLogicAndTail =
HeadEquality = @HeadCompare @HeadEqualityTail
HeadEqualityTail = == @HeadCompare
HeadEqualityTail = != @HeadCompare
HeadEqualityTail =
HeadCompare = @HeadBitOr @HeadCompareTail
HeadCompareTail = @CompareOp @HeadBitOr
HeadCompareTail =
HeadBitOr = @HeadBitXor @HeadOrBits
HeadOrBits = | @HeadBitXor @HeadOrBits
HeadOrBits =
HeadBitXor = @HeadBitAnd @HeadXorBits
HeadXorBits = ^ @HeadBitAnd @HeadXorBits
HeadXorBits =
HeadBitAnd = @HeadShift @HeadAndBits
HeadAndBits = & @HeadShift @HeadAndBits
HeadAndBits =
HeadShift = @HeadSum @HeadShiftTail
HeadShiftTail = << @HeadSum @HeadShiftTail
HeadShiftTail = >> @HeadSum @HeadShiftTail
HeadShiftTail =
HeadSum = @HeadProduct @HeadSumTail
HeadSumTail = + @HeadProduct @HeadSumTail
HeadSumTail = - @HeadProduct @HeadSumTail
HeadSumTail =
HeadProduct = @HeadUnary @HeadProductTail
HeadProductTail = * @HeadUnary @HeadProductTail
HeadProductTail = / @HeadUnary @HeadProductTail
HeadProductTail = % @HeadUnary @HeadProductTail
HeadProductTail =
HeadUnary = - @HeadUnary
HeadUnary = ! @HeadUnary
HeadUnary = ~ @HeadUnary
HeadUnary = @HeadAtom
# Only the first operand of a body item needs special dispatch. Operators re-enter Expr.
BodyExpr = @BodyLogicOr
BodyLogicOr = @BodyLogicAnd @LogicOrTail
BodyLogicAnd = @BodyEquality @LogicAndTail
BodyEquality = @BodyCompare @EqualityTail
BodyCompare = @BodyBitOr @CompareTail
BodyBitOr = @BodyBitXor @OrBits
BodyBitXor = @BodyBitAnd @XorBits
BodyBitAnd = @BodyShift @AndBits
BodyShift = @BodySum @ShiftTail
BodySum = @BodyProduct @SumTail
BodyProduct = @BodyUnary @ProductTail
BodyUnary = - @Unary
BodyUnary = ! @Unary
BodyUnary = ~ @Unary
BodyUnary = @BodyAtom
BodyAtom = @CommonAtom
# Each continuation resumes the precedence ladder after the operand already consumed.
ExprContinuation = @ProductTail @AfterProduct
AfterProduct = @SumTail @AfterSum
AfterSum = @ShiftTail @AfterShift
AfterShift = @AndBits @AfterBitAnd
AfterBitAnd = @XorBits @AfterBitXor
AfterBitXor = @OrBits @AfterBitOr
AfterBitOr = @CompareTail @AfterCompare
AfterCompare = @EqualityTail @AfterEquality
AfterEquality = @LogicAndTail @LogicOrTail

[4]
CommonAtom = INTEGER
CommonAtom = BYTE
CommonAtom = true
CommonAtom = false
CommonAtom = move IDENT
CommonAtom = @GroupAtom
CommonAtom = @ExactArithmetic
# The exact keyword requires its own opening brace, including in a condition head.
ExactArithmetic = exact { @Expr }
Body = let @LetHead = @Expr ; @Body
Body = return @Expr ; @Body
Body = @BodyExpr @ExprEnd
Body = @NamedBody
Body = @BlockItem
Body = @Loop @Body
Body = @AttributePrefix @AttributedBody
Body = break @LabelOpt ; @Body
Body = continue @LabelOpt ; @Body
Body =
Loop = @LoopLabel @LoopForm
AttributedBody = @Loop @Body
# isPostfixCall checks that the operand carrying termination permission is a call.
AttributedBody = @Atom @ExprContinuation @ExprEnd
LoopLabel = LABEL :
LoopLabel =
LoopForm = while @Head @Block
LoopForm = for @Binder from @Expr until @Head @Block
LabelOpt = LABEL
LabelOpt =
Binder = IDENT
Binder = WILDCARD
Attrs = @AttributePrefix
Attrs =
AttributePrefix = @Attribute @Attrs
Attribute = #[ IDENT @AttrArgs ]
Unary = - @Unary
Unary = ! @Unary
Unary = ~ @Unary
Unary = @AttributePrefix @Atom
Unary = @Atom
# Body dispatches a leading AttributePrefix through AttributedBody. HeadUnary accepts it directly.
HeadUnary = - @HeadUnary
HeadUnary = ! @HeadUnary
HeadUnary = ~ @HeadUnary
HeadUnary = @AttributePrefix @HeadAtom
HeadUnary = @HeadAtom
AttrArgs = ( @AttributeArgs )
AttrArgs =
# Attribute strings have their own alternative until STRING joins CommonAtom in slice 11.
AttributeArgs = STRING
AttributeArgs = @Args
Args = @Expr @ArgTail
Args =
ArgTail = , @Args
ArgTail =

[5]
Program = @Structs @Functions
Functions = @Attrs fn IDENT ( @Params ) -> @Type @Block @MoreFunctions
MoreFunctions = @Functions
MoreFunctions =
Params = @Binder : @Type @ParamTail
Params =
ParamTail = , @Params
ParamTail =
# From slice 5, ArgTail permits a trailing comma after the last ordinary call operand.
CallArgs = @TargetArgument , @Expr @ArgTail
CallArgs = @Args

[6]
Program = @Items
Body = let @LetHead = @Expr ; @Body
Body = return @ReturnValue ; @Body
Body = @BodyExpr @ExprEnd
Body = @NamedBody
Body = @BlockItem
Body = @Loop @Body
Body = @AttributePrefix @AttributedBody
Body = break @LabelOpt ; @Body
Body = continue @LabelOpt ; @Body
Body =
NamedBody = IDENT @BodyNameTail
NamedBody = @PrimitivePath @NameCall @ExprContinuation @ExprEnd
Items = @Item @Items
Items =
Item = @Attrs @Decl
Decl = fn IDENT ( @Params ) -> @Type @Block
Decl = struct @CopyOpt IDENT { @Fields }
Decl = enum @CopyOpt IDENT { @Variants }
Decl = type IDENT = @Type ;
CopyOpt = Copy
CopyOpt =
Fields = IDENT : @Type @FieldTail
Fields =
FieldTail = , @Fields
FieldTail =
Variants = IDENT @VariantTail @MoreVariants
VariantTail = { @VariantFields }
VariantTail =
VariantFields = IDENT : @Type @VariantFieldTail
VariantFields =
VariantFieldTail = , @VariantFields
VariantFieldTail =
MoreVariants = , @VariantsOpt
MoreVariants =
VariantsOpt = @Variants
VariantsOpt =
Type = u8
Type = @Primitive
Type = @Path
Path = IDENT @PathTail
PrimitivePath = u8 :: IDENT @PathTail
PrimitivePath = @Primitive :: IDENT @PathTail
PathTail = :: @QualifiedTail
PathTail =
QualifiedTail = IDENT @PathTail
Atom = @CommonAtom
Atom = @BlockExpr
Atom = IDENT @PathTail @NameTail
Atom = @PrimitivePath @NameCall
HeadAtom = @CommonAtom
HeadAtom = @BlockExpr
HeadAtom = IDENT @PathTail @HeadNameTail
HeadAtom = @PrimitivePath @NameCall
NameTail = @NameCall
NameTail = @NameLiteral
NameTail = @Postfix
NameLiteral = { @Initializers }
BodyNameTail = @NameCall @ExprContinuation @ExprEnd
BodyNameTail = @NameLiteral @ExprContinuation @ExprEnd
BodyNameTail = :: @QualifiedTail @NameTail @ExprContinuation @ExprEnd
BodyNameTail = @PlaceTail
GroupAtom = ( @Group ) @Postfix
PlaceTail = @Projection @PlaceTail
PlaceTail = = @Expr ; @Body
PlaceTail = @ExprContinuation @ExprEnd
HeadNameTail = @NameCall
HeadNameTail = @Postfix
Postfix = @Projection @Postfix
Postfix =
Projection = . IDENT
Initializers = IDENT : @Expr @InitializerTail
Initializers =
InitializerTail = , @Initializers
InitializerTail =
LetHead = IDENT @LetTail
# LetTail admits both an annotated mutable binding and PAT-11 mutable destructuring.
LetHead = mut IDENT @LetTail
LetHead = WILDCARD : @Type
LetTail = : @Type
LetTail = { @PatternFields }
LetTail = :: IDENT @DestructurePath
DestructurePath = :: IDENT @DestructurePath
DestructurePath = { @PatternFields }
PatternFields = IDENT : @Binder @MorePatternFields
PatternFields =
MorePatternFields = , @PatternFields
MorePatternFields =
BlockExpr = if @Head @Block else @ValueElse
BlockExpr = @Match
BlockItem = @BlockStmt @Body
BlockItem = @Match @MatchEnd
# A trailing match can continue on binary-only tokens. Minus starts the next body item.
MatchEnd = @Body
# Slice 7 removes these two alternatives when * and & can begin the next body item.
MatchEnd = * @Unary @ExprContinuation
MatchEnd = & @Shift @AfterShift
MatchEnd = @MatchContinuation
MatchContinuation = / @Unary @ExprContinuation
MatchContinuation = % @Unary @ExprContinuation
MatchContinuation = + @Product @AfterProduct
MatchContinuation = << @Sum @AfterSum
MatchContinuation = >> @Sum @AfterSum
MatchContinuation = ^ @BitAnd @AfterBitAnd
MatchContinuation = | @BitXor @AfterBitXor
MatchContinuation = @CompareOp @BitOr @AfterCompare
MatchContinuation = == @Compare @AfterEquality
MatchContinuation = != @Compare @AfterEquality
MatchContinuation = && @Equality @AfterEquality
MatchContinuation = || @LogicAnd @LogicOrTail
Match = match @Head { @Arms }
Arms = @Pattern @PatternAlternatives => @ArmBody , @Arms
Arms =
PatternAlternatives = | @Pattern @PatternAlternatives
PatternAlternatives =
ArmBody = @Expr
ArmBody = @Block
ArmBody = return @ReturnValue
ReturnValue = @Expr
# EDIT (ReturnValue): the empty payload `ReturnValue =` is dropped; decisions.md:1249 refuses `return ; }` in every slice.
Pattern = IDENT @VariantPattern
Pattern = WILDCARD
Pattern = INTEGER
Pattern = - INTEGER
Pattern = BYTE
Pattern = true
Pattern = false
VariantPattern = :: IDENT @QualifiedPattern
VariantPattern =
QualifiedPattern = :: IDENT @QualifiedPattern
QualifiedPattern = { @VariantPatternFields }
QualifiedPattern =
VariantPatternFields = ..
VariantPatternFields = @PatternFields

[7]
Type = u8
Type = @Primitive
Type = @Path
Type = & @MutOpt @Type
Type = [ @Type ; @Expr ]
MutOpt = mut
MutOpt =
Unary = - @Unary
Unary = ! @Unary
Unary = ~ @Unary
Unary = * IDENT
Unary = & @MutOpt @Unary
Unary = @AttributePrefix @Atom
Unary = @Atom
# NamedBody also dispatches a named dereference or a primitive-qualified call.
NamedBody = IDENT @BodyNameTail
NamedBody = * IDENT @DerefTail
NamedBody = @PrimitivePath @NameCall @ExprContinuation @ExprEnd
DerefTail = = @Expr ; @Body
DerefTail = @ExprContinuation @ExprEnd
Atom = @CommonAtom
Atom = @BlockExpr
Atom = IDENT @PathTail @NameTail
Atom = @PrimitivePath @NameCall
Atom = @GroupAtom
HeadAtom = @CommonAtom
HeadAtom = @BlockExpr
HeadAtom = IDENT @PathTail @HeadNameTail
HeadAtom = @PrimitivePath @NameCall
HeadAtom = @GroupAtom
# Body excludes GroupAtom so ( dispatches uniquely through GroupedBody.
Body = let @LetHead = @Expr ; @Body
Body = return @ReturnValue ; @Body
Body = @BodyExpr @ExprEnd
Body = @NamedBody
Body = @GroupedBody
Body = @BlockItem
Body = @Loop @Body
Body = @AttributePrefix @AttributedBody
Body = break @LabelOpt ; @Body
Body = continue @LabelOpt ; @Body
Body =
GroupedBody = ( @Group ) @PlaceTail
CommonAtom = INTEGER
CommonAtom = BYTE
CommonAtom = true
CommonAtom = false
CommonAtom = move IDENT
CommonAtom = @ExactArithmetic
CommonAtom = [ @Expr @ArrayTail ]
BlockExpr = if @Head @Block else @ValueElse
BlockExpr = @Match
BlockExpr = @Borrow
BlockStmt = if @Head @Block @StmtElse
BlockStmt = @Borrow
Borrow = borrow @MutOpt IDENT = @BorrowPlace @BorrowRange @Block @BorrowElse
# OD121 requires (*p).f for a projected dereference. The bare * IDENT has no Postfix.
BorrowPlace = IDENT @Postfix
BorrowPlace = * IDENT
BorrowPlace = ( @BorrowPlace ) @Postfix
ArrayTail = @ArgTail
ArrayTail = ; @Expr
BorrowElse = else @Block
BorrowElse =
BorrowRange = from @Expr until @Head
BorrowRange =
Projection = . IDENT
Projection = [ @Expr ]
HeadUnary = - @HeadUnary
HeadUnary = ! @HeadUnary
HeadUnary = ~ @HeadUnary
HeadUnary = * IDENT
HeadUnary = & @MutOpt @HeadUnary
HeadUnary = @AttributePrefix @HeadAtom
HeadUnary = @HeadAtom
# Body dispatches * through NamedBody and AttributePrefix through AttributedBody.
BodyUnary = - @Unary
BodyUnary = ! @Unary
BodyUnary = ~ @Unary
BodyUnary = & @MutOpt @Unary
BodyUnary = @BodyAtom
# Minus, dereference and borrow can now start the next body item after a match.
MatchEnd = @Body
MatchEnd = @MatchContinuation

[8]
Item = @Attrs @Visibility @Decl
Fields = @Visibility IDENT : @Type @FieldTail
Fields =
Visibility = pub
Visibility =
Decl = fn IDENT ( @Params ) -> @Type @Block
Decl = struct @CopyOpt IDENT { @Fields }
Decl = enum @CopyOpt IDENT { @Variants }
Decl = type IDENT = @Type ;
Decl = const IDENT : @Type = @ConstExpr ;
Decl = mod IDENT ;
Decl = @Import
Import = import IDENT :: @ImportPart ;
ImportPart = IDENT :: @ImportPart
ImportPart = { @ImportNames }
ImportNames = IDENT @MoreImports
MoreImports = , @ImportNamesOpt
MoreImports =
ImportNamesOpt = @ImportNames
ImportNamesOpt =
ConstAtom = INTEGER
ConstAtom = BYTE
ConstAtom = true
ConstAtom = false
ConstAtom = ( @ConstExpr )
ConstAtom = IDENT @ConstNameTail
ConstNameTail = :: IDENT @ConstPathTail
ConstNameTail = ( @ConstArgs )
ConstNameTail =
ConstPathTail = :: IDENT @ConstPathTail
ConstPathTail =
# In a constant call, a comma after the first operand requires a second operand.
ConstArgs = @TargetArgument , @ConstExpr @ConstSecondArg
ConstSecondArg = , @ConstExpr
ConstSecondArg =
# Constants use scalar operators. Calls accept widen, wrapping_* and saturating_* at their fixed arities.
ConstExpr = @ConstLogicOr
ConstLogicOr = @ConstLogicAnd @ConstLogicOrTail
ConstLogicOrTail = || @ConstLogicAnd @ConstLogicOrTail
ConstLogicOrTail =
ConstLogicAnd = @ConstEquality @ConstLogicAndTail
ConstLogicAndTail = && @ConstEquality @ConstLogicAndTail
ConstLogicAndTail =
ConstEquality = @ConstCompare @ConstEqualityTail
ConstEqualityTail = == @ConstCompare
ConstEqualityTail = != @ConstCompare
ConstEqualityTail =
ConstCompare = @ConstBitOr @ConstCompareTail
ConstCompareTail = @CompareOp @ConstBitOr
ConstCompareTail =
ConstBitOr = @ConstBitXor @ConstOrBits
ConstOrBits = | @ConstBitXor @ConstOrBits
ConstOrBits =
ConstBitXor = @ConstBitAnd @ConstXorBits
ConstXorBits = ^ @ConstBitAnd @ConstXorBits
ConstXorBits =
ConstBitAnd = @ConstShift @ConstAndBits
ConstAndBits = & @ConstShift @ConstAndBits
ConstAndBits =
ConstShift = @ConstSum @ConstShiftTail
ConstShiftTail = << @ConstSum @ConstShiftTail
ConstShiftTail = >> @ConstSum @ConstShiftTail
ConstShiftTail =
ConstSum = @ConstProduct @ConstSumTail
ConstSumTail = + @ConstProduct @ConstSumTail
ConstSumTail = - @ConstProduct @ConstSumTail
ConstSumTail =
ConstProduct = @ConstUnary @ConstProductTail
ConstProductTail = * @ConstUnary @ConstProductTail
ConstProductTail = / @ConstUnary @ConstProductTail
ConstProductTail = % @ConstUnary @ConstProductTail
ConstProductTail =
ConstUnary = - @ConstUnary
ConstUnary = ! @ConstUnary
ConstUnary = ~ @ConstUnary
ConstUnary = @ConstAtom

[9]
Decl = @Function
Decl = struct @CopyOpt IDENT @Generics { @Fields }
Decl = enum @CopyOpt IDENT @Generics { @Variants }
Decl = type IDENT @Generics = @Type ;
Decl = const IDENT : @Type = @ConstExpr ;
Decl = mod IDENT ;
Decl = @Import
Decl = trait IDENT { @TraitMembers }
Decl = impl @ImplHeader { @ImplMembers }
Function = fn IDENT @Generics ( @Params ) -> @Type @Block
TraitMembers = @Attrs fn IDENT ( @Params ) -> @Type ; @TraitMembers
TraitMembers =
ImplMembers = @Attrs @Visibility @Function @ImplMembers
ImplMembers =
# OD89 permits for Type only when the impl has no capability parameters.
ImplHeader = @Type @ImplTarget
ImplHeader = < @ImplParams
ImplParams = IDENT @Bound @ImplTypeParamTail
ImplParams = cap IDENT @CapParamTail @ImplCapClose
ImplTypeParamTail = , @ImplAfterComma
ImplTypeParamTail = @ImplTypeClose
ImplAfterComma = @ImplParams
ImplAfterComma = @ImplTypeClose
ImplTypeClose = > @Type @ImplTarget
ImplCapClose = > @Type
ImplTarget = for @Type
ImplTarget =
Generics = < @GenericParams >
Generics =
GenericParams = IDENT @Bound @TypeParamTail
GenericParams = cap IDENT @CapParamTail
Bound = : @BoundName @MoreBounds
Bound =
BoundName = Copy
BoundName = @TypePath
MoreBounds = + @BoundName @MoreBounds
MoreBounds =
TypeParamTail = , @GenericParamsOpt
TypeParamTail =
GenericParamsOpt = @GenericParams
GenericParamsOpt =
CapParamTail = , @CapParamAfterComma
CapParamTail =
CapParamAfterComma = cap IDENT @CapParamTail
CapParamAfterComma =
Type = u8
Type = @Primitive
Type = IDENT @TypeNameTail
Type = Self
Type = & @MutOpt @Type
Type = [ @Type ; @Expr ]
TypePath = IDENT @TraitPathTail
TraitPathTail = :: IDENT @TraitPathTail
TraitPathTail =
TypeNameTail = :: IDENT @TypeNameTail
TypeNameTail = @TypeArgsOpt
TypeArgsOpt = @TypeArgs
TypeArgsOpt =
TypeArgs = < @TypeArg >
# TypeArg expands Type inline to share IDENT between a type argument and a capability union C + D.
TypeArg = IDENT @NamedArg
TypeArg = u8 @MoreTypeArgs
TypeArg = @Primitive @MoreTypeArgs
TypeArg = Self @MoreTypeArgs
TypeArg = & @MutOpt @Type @MoreTypeArgs
TypeArg = [ @Type ; @Expr ] @MoreTypeArgs
TypeArg = @FixedCapability @CapUnion @MoreCapArgs
TypeArg = { } @MoreCapArgs
# Resolution classifies a bare argument. A plus identifies a capability set.
NamedArg = + @Capability @CapUnion @MoreCapArgs
NamedArg = @TypeNameTail @MoreTypeArgs
MoreTypeArgs = , @TypeArgOpt
MoreTypeArgs =
TypeArgOpt = @TypeArg
TypeArgOpt =
MoreCapArgs = , @CapArgOpt
MoreCapArgs =
CapArgOpt = @CapArg
CapArgOpt =
CapArg = @Capability @CapUnion @MoreCapArgs
CapArg = { } @MoreCapArgs
CapUnion = + @Capability @CapUnion
CapUnion =
Capability = @FixedCapability
Capability = IDENT
FixedCapability = Fs
FixedCapability = Network
FixedCapability = Env
FixedCapability = Time
FixedCapability = Alloc
FixedCapability = Device
FixedCapability = Console
FixedCapability = Process
FixedCapability = Unsafe
FixedCapability = Entropy
QualifiedTail = IDENT @PathTail
QualifiedTail = @TypeArgs @AppliedPathTail
AppliedPathTail = :: IDENT @PathTail
AppliedPathTail =
Body = let @LetHead = @Expr ; @Body
Body = return @ReturnValue ; @Body
Body = @BodyExpr @ExprEnd
Body = @NamedBody
Body = @GroupedBody
Body = @BlockItem
Body = @Loop @Body
Body = @AttributePrefix @AttributedBody
Body = break @LabelOpt ; @Body
Body = continue @LabelOpt ; @Body
Body = defer @Path @NameCall ; @Body
Body =

[10]
Decl = @Function
Decl = spec fn IDENT @Generics ( @Params ) -> @Type = @ProofExpr ;
Decl = struct @CopyOpt IDENT @Generics { @Fields }
Decl = enum @CopyOpt IDENT @Generics { @Variants }
Decl = type IDENT @Generics = @Type ;
Decl = const IDENT : @Type = @ConstExpr ;
Decl = mod IDENT ;
Decl = @Import
Decl = trait IDENT { @TraitMembers }
Decl = impl @ImplHeader { @ImplMembers }
Body = let @LetHead = @Expr ; @Body
Body = return @ReturnValue ; @Body
Body = @BodyExpr @ExprEnd
Body = @NamedBody
Body = @GroupedBody
Body = @BlockItem
Body = @Loop @Body
Body = @AttributePrefix @AttributedBody
Body = break @LabelOpt ; @Body
Body = continue @LabelOpt ; @Body
Body = defer @Path @NameCall ; @Body
Body = ghost let IDENT : @Type = @ProofExpr ; @Body
Body = assert ( @ProofExpr ) @By ; @Body
Body = assume @ProofExpr ; @Body
Body =
ProofExpr = @Expr
By = by @Path ( @ProofArgs )
By =
ProofArgs = @Args

[11]
# EDIT (Primitive): char joins at slice 11, decisions.md:1268-1274.
Primitive = i8
Primitive = i16
Primitive = i32
Primitive = i64
Primitive = u16
Primitive = u32
Primitive = u64
Primitive = bool
Primitive = Unit
Primitive = char
AttributeArgs = @Args
TraitMembers = @Attrs fn IDENT ( @Params ) @With -> @Type ; @TraitMembers
TraitMembers =
Function = fn IDENT @Generics ( @Params ) @With -> @Type @Block
With = with ( @GrantArgs )
With =
GrantArgs = @Capability @GrantTail
GrantArgs =
GrantTail = , @GrantArgs
GrantTail =
CommonAtom = INTEGER
CommonAtom = BYTE
CommonAtom = STRING
CommonAtom = true
CommonAtom = false
CommonAtom = move IDENT
CommonAtom = @ExactArithmetic
CommonAtom = [ @Expr @ArrayTail ]
"#

end ConcreteChecks.IndependentSpec.Grammar
