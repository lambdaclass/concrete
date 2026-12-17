import Lean

/-!
# Lean's own source ranges of a module's commands and declarations

The wrong-compiler runner (`scripts/checks/compiler/wrong_compiler.lean`, `attributeError`) credits a
build error to a theorem only when the error's position lies inside that theorem's own source
range as Lean records it, never by searching the text backwards for a line that looks like a
declaration. This helper elaborates each FILE given (a path relative to the working directory,
module name from its path) through Lean's frontend, as `lake env` sets up the search path, and
prints on stdout, tab-separated:

    command      FILE  LINE  COLUMN  END-LINE  END-COLUMN
    declaration  FILE  KIND  NAME  LINE  COLUMN  END-LINE  END-COLUMN

one `command` line per command the frontend parsed with a non-empty extent (its syntax range:
Lean's command boundaries)
and one `declaration` line per declaration of the module with a declaration range
(`declRangeExt`, the range `#print`/go-to-definition use: the whole declaration, from its doc
comment and modifiers to its end), KIND `theorem` for a theorem (`ConstantInfo.thmInfo`) and
`other` for anything else. Lines are 1-based and columns 0-based codepoints, as Lean and Lake print
a message's position. An end is exclusive. Lean adds a declaration's range once its header
elaborates, so a theorem whose proof fails still has one; a declaration whose header fails has
none, and an error there is credited to nothing (INCOMPLETE). Elaboration uses Lean's default
options: a range is the extent of the command's syntax, which no option changes.

The ranges come from the file as it is (the mutant's source), not from a built `.olean`, which a
module that fails to build does not have. A name containing a tab or a newline is not printed.
The exit status is 0 when every file was elaborated (its own errors are expected: they are what
is being attributed); a file that cannot be read, or imports that cannot be loaded, exits 1
(a tool failure for the runner).
-/

open Lean Elab

/-- `Concrete/Foo/Bar.lean` → `Concrete.Foo.Bar`. -/
def moduleOf (file : String) : Name :=
  ((file.dropSuffix ".lean").toString.splitOn "/").foldl (fun n s => .str n s) .anonymous

unsafe def main (args : List String) : IO UInt32 := do
  initSearchPath (← findSysroot)
  for file in args do
    -- Every import resets the permission, so each file asks for it again.
    enableInitializersExecution
    let input ← IO.FS.readFile file
    let inputCtx := Parser.mkInputContext input file
    let (header, parserState, messages) ← Parser.parseHeader inputCtx
    let (env, messages) ← processHeader header {} messages inputCtx (mainModule := moduleOf file)
    if messages.hasErrors then
      IO.eprintln s!"declaration_ranges: {file}: its imports could not be loaded"
      for m in messages.toList do IO.eprintln (← m.toString)
      return 1
    let s ← IO.processCommands inputCtx parserState (Command.mkState env messages {})
    let fm := inputCtx.fileMap
    for stx in s.commands do
      -- The end of input is a command with no extent: it holds no position and is not printed.
      if let (some a, some b) := (stx.getPos?, stx.getTailPos?) then
        if a == b then continue
        let p := fm.toPosition a
        let q := fm.toPosition b
        IO.println s!"command\t{file}\t{p.line}\t{p.column}\t{q.line}\t{q.column}"
    let env := s.commandState.env
    for (n, r) in (declRangeExt.getState env).toList do
      let name := toString n
      if name.contains '\t' || name.contains '\n' then continue
      let kind := match env.find? n with
        | some (.thmInfo _) => "theorem"
        | _ => "other"
      IO.println s!"declaration\t{file}\t{kind}\t{name}\t{r.range.pos.line}\t{r.range.pos.column}\t{r.range.endPos.line}\t{r.range.endPos.column}"
  return 0
