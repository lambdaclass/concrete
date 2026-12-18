# Native stack use of `concrete build`

Which functions of `concrete build` recurse on the native stack, and what bounds the depth of each
(audit 2026-12-11 B6, round 3). The stack the bounds are sized for, the source limits that bound the
last class and the measurements behind them are in
[`Driver/SourceLimits.lean`](../../Concrete/Driver/SourceLimits.lean).

## How the list was made

On commit 55d9676f (2026-12-12; the later commits of round 3 change no Lean source, only goldens,
controls and documents):

1. The C that Lean generates for the 264 modules linked into the `concrete` executable (those its
   link command, `.lake/build/bin/concrete.rsp`, names), this package's and lean-compiler-backend's
   (`.lake/build/ir`). Lean compiles a call of a function to itself in tail position into a loop,
   so every call left in the C grows the native stack.
2. A call graph with an edge from each function to every function or constant its body names. A
   closure counts as a call, since whoever receives it may apply it. Restricted to what `main`
   reaches: 19,002 functions.
3. Its strongly connected components that contain a cycle: 183. Merging Lean's specializations of
   one source function leaves the 146 entries below.
4. The 142 functions of Lean's own library (`Init`, `Std`, `Lean`) that the build calls, read in
   the machine code of the linked binary: six call themselves other than by a jump.

The method misses recursion that stays entirely inside Lean's library across several of its
functions, and recursion through a library function that applies a closure unless the closure calls
back into the build's own code (then step 2 sees the cycle). It does not measure frame sizes; the
measurements in `SourceLimits.lean` do.

## Constant stack since round 3

These recursed once per byte or bit of a single token or argument, below the reach of the token
limit. Each keeps its definition and its proofs; the compiler runs a loop proved equal to it
(`@[csimp]`, for the lexer on the whole `lexStream`), so none of them is a cycle any more:

| Function | Depth before | Now |
| --- | --- | --- |
| `Concrete.Lex.scanIdentBody` (identifiers, labels, integer suffixes) | one frame per byte | `LexWork.lean`, `scanIdentLoop` |
| `Concrete.Lex.stringBody` | one frame per scalar | `LexWork.lean`, `stringLoop` |
| `Concrete.Lex.boundedDigits` | one frame per digit, at most 1,025 | `LexWork.lean`, `digitsLoop` |
| `Concrete.Lex.longestMatchAux` | one frame per entry of the punctuation table | `LexWork.lean`, `matchLoop` |
| `ConcreteSpec.NameTrie.lookupWithWork`, `insertWithWork` | one frame per bit (eight per byte of a name) | `lookupWithWorkTR`, `insertWithWorkTR` |
| `ConcreteSpec.Core.SourcePath.scan` | one frame per `/` of the source path argument | `scanTR` |

The two NameTrie forms are reached from admission's metering roots, so they are not bare
accumulator loops: they walk the key through `WorkM.loop`, the reviewed constant-stack traversal,
and charge each step as they take it, and the SSA metering audit
(`scripts/checks/compiler/ssa_metering.lean`) scans them as the code that runs. Their `@[csimp]`
theorems equate the whole `WorkM` value, cost included.

`tests.sh` (`tests:token-length`) builds a program with a million-byte name and refuses a
million-byte string, unterminated string, label and integer suffix, and a 120,000-byte path, all
under a 2 MiB thread stack.

## Bounded by fixed data

The depth depends only on the registered grammar or a table built into the compiler:
`GrammarVerification.SparseTree.fill`, `Test.code`, `Test.width`, `indexRows`,
`List.foldr` in `RawGrammar.positions`, `GrammarData.Authority.firstSlice`,
`StageGrammar.Action.cost`, `Action.eval` and `zeroTokenStepBound`.

## Bounded by a width or a digit count

`Mem.leBytes` and `Mem.leValue` (the bytes of one scalar, at most 8); `earlyLiteralBytes` (the same); `groupedDigits.group` and
`EmitLCB.natDigitsRev` (the decimal digits of one number); the SSA checker's
key encoders `natKey`, `natKeyM`, `shortKey`, `shortTable` and `chunkBits` (the bits of one
number).

## Bounded by `Concrete.toml`'s own limits

`Manifest.value`, `value_array`, `value_inlineTable`, `path`, `dottedPrefixes` and `joined`: the
manifest is refused above 65,536 bytes (`SizeAccepted@1`) and above nesting 16
(`DepthAccepted@3`), arrays, inline tables and dotted keys alike. Manifests of 40 to 60 KB nesting
arrays, inline tables or dotted keys 10,000 to 30,000 deep, or holding a 60,000-byte key or
string, were refused without aborting under a 1 MiB thread stack.

## Logarithmic, or bounded by the file system

`Std.DTreeMap` `insert`, `erase`, `foldrM`, `minView` and `maxView` (balanced trees: the depth is
logarithmic in the size). `IO.FS.createDirAll` recurses once per missing directory of the output
path, which the system's path length limit bounds. `SourcePathSpan.PathIndex.insert` and
`KeyConstruct.mapSiblingKeysImpl.go` run over the project's source files: one in slice 0.

## Bounded by the token count and the nesting

Everything else recurses over the program: lists of tokens, statements, bindings, operands,
instructions, slots, blocks or functions, or trees whose depth the program's length bounds (a
chain `1 + 0 + … + 0` is a tree as deep as it is long). The token limit (8,192) and the nesting
limit (256) bound all of them; that the stack this takes stays within 8 MiB is measured, not
proved (`SourceLimits.lean`, "Measurements").

* **Parser and decoders**: `StageGrammar.parseSymbol` and `parseArgs` (sealed); `decodeExpr0`,
  `decodeAtom0`, `decodeProduct0`, `decodeSumTail0`, `decodeBody0` (sealed) and the charged forms
  the driver runs in their place (`ElaborationWork.decodeExprWork` and its siblings, of the same
  shape except that the sum tail is a loop); the slice-1 decoders
  `decodeExpr1`, `decodeAtom1`, `decodeProduct1`, `decodeSumTail1`, `decodeBody1`,
  `decodeDecls1`.
* **Surface preparation and admission**: `SurfacePreparation.body0Work`, `expr0Work`,
  `expr1Work`, `earlyEval`, `operandSpanWithWork`, `packAtomKeys`, `relatedWithWork`,
  `Layout.WellFormed` with `LayoutFields.check`, `Layout`'s decidable equality (sealed,
  `StageInterface.lean`); `Admission.emitSelectionWork`, `NameTrie.indexDeclarationsWork` (over
  the declarations), `IndexedContext.readAtomsWithWork`, `IndexedContext.incrementPath`,
  `AList.erase`.
* **Core, MIR and memory**: `LowerMIR.lowerBindings`, `Memory.classifyArgs`, `walkEntries`,
  `placeBody`, `Validate.toLogicalArgs`; `Interfaces.Args.formationOperands`, `identities`,
  `ssaReads`, `bindingEvents`, `MIR.logicalArgs`, `scanBindings`, `decodeArgs`, `foldPasses`,
  `foldMeteredPasses`; `Chain.SlotSeq.slots`; the hash map behind `groupTable`
  (`AssocList.replace`, one bucket's chain).
* **SSA lowering**: `ReferenceSSA.Register.lowerFunctions`, `lowerBlocks`, `lowerInsts`,
  `lowerOperands`, `lowerArgs`, `lowerParams`, `lowerDestructureBindings`, `allocFreshParams`,
  `buildBlockPlansWith`, `envFromSlots`, `gatherSlotArgs`; `SSALifetimes.visit`.
* **SSA checker** (`SSARenamingCheck`, `SSAStaticCheck`): its monad `CheckM` passes the budget
  through closures, so each of its list traversals recurses once per element whatever the source's
  shape: `requireEach`, `requireColumnsEqual`, `meteredAll`, `meteredAny`, `meteredAppend`,
  `meteredArgsRows`, `meteredDedupLoop`, `meteredErase`, `meteredFilter`,
  `meteredFilterMapOption`, `meteredFilterMapWith`, `meteredFindWith`, `meteredFlatMap`,
  `meteredFoldl`, `meteredFoldr`, `meteredGet`, `meteredLength`, `meteredListEq`,
  `meteredLookup`, `meteredMap`, `meteredParams`, `meteredZipIdx`, `stripPrefix`,
  `takeMatchWith`, `matchAllWith`, `List.forIn` loops (`chargeDest`, `chargeRows`, `eachRow`,
  `meteredEq`, `argReadsValueMetered`), `checkArgs`, `checkOperands`, `checkPlaces`,
  `checkBindings`, `CheckEnv.checkBindings`, `checkBlocks`, `checkFunctions`, `checkPlanRows`,
  `checkDistinctSmall`, `Terminal.checkParams`, `Terminal.checkSlots`, `CheckEnv.ofSlots`,
  `ofSlotsMetered`, `argumentEvents`, `walk`, `flood`, `indexClosureRows`, `dedupIndexedLoop`,
  `arrayRowsFrom`, `findArrayFrom`, `KeyBuckets.build`, `KeySet.build`, `TrieIndex.buildWith`,
  `KeyTrie.find`, `KeyTrie.put`, `listKey`, `listKeyM`; `checkFrameRows`, `equalFields` with
  `equalLayout`, `matchFunctionAdds`.
* **Emitters and lean-compiler-backend**: `EmitLCB.withOffsets`, `LLVM.callArgs`,
  `Runtime.indexedFrom`; `Parser.parseArguments`, `parseParameters`, `StackMIR.commitPhis`,
  `stageIndexedPhis`, `SSA.readAt`, `AMD64ABI.walk`, `BoundedDominance.pack`,
  the quicksort in `Allocation.prioritize` (`Array.qsort`, linear depth at worst), and the hash
  maps of `CFG.build`, `Optimize`, `Selection.useCounts` and `SSA.readAt` (`AssocList.replace`,
  `AssocList.erase`).
* **Lean's library**: `List.zip` (its `zipWith` is not tail recursive in Lean 4.35), over operand,
  argument and parameter lists.

Making the passes in this class run in constant stack, rather than bounding them by the token
limit, needs the sealed parser, decoders and surface preparation changed at the next reseal, and
the SSA checker's combinators rewritten; neither is part of round 3.
