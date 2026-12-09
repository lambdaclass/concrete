import Concrete.NativeImage.Census
import Concrete.Artifact.Sha256
import Concrete.Native.Build

/-!
# The opcode census check (ROADMAP R-0754)

Run from the repository root, inside `nix develop`. `scripts/checks/compiler/tests.sh` compiles
it as an executable in its own workspace (`native_image_census.toml`, beside a `workspace` link to
the repository), which takes seconds where `lake env lean --run` on this file takes minutes:

    D=$(mktemp -d); ln -s "$PWD" $D/workspace; cp lean-toolchain $D/
    cp scripts/checks/compiler/native_image_census.lean $D/Main.lean
    cp scripts/checks/compiler/native_image_census.toml $D/lakefile.toml
    lake -d $D build && $D/.lake/build/bin/native-image-census            # check
    $D/.lake/build/bin/native-image-census --update                        # regenerate

For each committed slice-0 fixture image under `tests/golden/native_image/<target>/` it parses the
image with the proved ELF64 reader (`Concrete.NativeImage.Elf64.parse`), renders its program
headers and its census (`Concrete.NativeImage.Census`: the encoding forms of the swept and of the
reachable code, the reachable indirect transfers and system calls), and compares the result with
`tests/golden/native_image/census-<target>.txt`. It also renders each image's header prefix and
size as `ConcreteChecks/NativeImage/Fixtures.lean`, which the kernel-checked reader controls parse,
and requires that file to match. Fails closed: a refused or missing image, a reachable instruction
the decoder does not know, a stray direct target, an incomplete closure and any difference fail.

**The images are the ones the current tree builds.** When the host is one of the census targets
(`CONCRETE_NATIVE_TARGET`, set by `nix develop`), the check rebuilds that target's four images from
`tests/slice0/answer.con` (checked route) and `tests/slice0/trap.con` (unchecked route) the way
`concrete build` does: the registered backend outputs (`Driver.loadRun` at the production
profile, as the Nix package's fixtures are emitted) through the native plans (`Native.llvmPlan`,
`Native.lcbPlan`) run by the build runner under the pinned policy (`Native.runAccepted`,
`CONCRETE_NATIVE_POLICY`), and requires them byte-identical to the committed images. `--update`
writes the rebuilt images first. The other target's images are compared with a fresh native build
by the Nix package check of that target (`nix/QualifyPolicy.lean`, the `nix-package` CI job).

**The decoders are cross-checked against `llvm-objdump`** (`$CONCRETE_SLICE0_LLVM/llvm-objdump`,
LLVM 21, pinned by `nix develop`; run as a subprocess here, in a test, never by the compiler). On
every address objdump disassembles, the census has an instruction of the same length; an encoding
the census does not know is exactly one objdump does not know; `udf` agrees; and no census form
covers two instructions: on x86-64 each form has exactly one objdump mnemonic, and on AArch64 at
most one that is not an alias (objdump prints aliases such as `mov` for `orr`/`movz`, and LLVM 21
ignores `-M no-aliases` for AArch64).

Controls run first, on altered copies of a real image of each target, and require the failure:
a flipped code byte changes the census, a broken magic number is refused, and an unknown encoding
planted at a reachable address is reported unknown. Decoder controls require that a bare `REX`
prefix, `REX.B` on `90`, and `REX.W` with `66` on an immediate each change the form or length.
-/

open Concrete.NativeImage Concrete.NativeImage.Census Concrete.NativeImage.Elf64 System
open Concrete Concrete.Backend

def imageRoot : FilePath := "tests/golden/native_image"
def fixturePath : FilePath := "ConcreteChecks/NativeImage/Fixtures.lean"

/-- The committed images of each target, in census column order: program, backend. -/
def images : List (String × String) :=
  [("answer", "lcb"), ("answer", "llvm"), ("trap", "lcb"), ("trap", "llvm")]
def targets : List Target := [.x86_64Linux, .aarch64Linux]

def imageName (program backend : String) : String := s!"{program}-{backend}"

def hex2 (n : Nat) : String :=
  let d := Nat.toDigits 16 n
  String.ofList (if d.length < 2 then '0' :: d else d)

def hexBytes (b : ByteArray) : String := String.join (b.toList.map fun x => hex2 x.toNat)

def sha256 (b : ByteArray) : String :=
  match Concrete.Artifact.Sha256.hash b with
  | some d => hexBytes d
  | none => "too-large"

def leanName (t : Target) (image : String) : String :=
  let tn := match t with | .x86_64Linux => "x86_64Linux" | .aarch64Linux => "aarch64Linux"
  tn ++ "_" ++ image.replace "-" "_"

def fail {α : Type} (message : String) : IO α := throw (IO.userError message)

/-! ## Fresh build of the current tree -/

def policyTarget : Target → NativePolicy.Target
  | .x86_64Linux => .x86Linux
  | .aarch64Linux => .armLinux

/-- Build one program's two images in `stage` the way `concrete build` does, and return them. -/
def buildProgram (t : Target) (policy : NativePolicy.Policy) (program : String)
    (route : Interfaces.Route) (stage : FilePath) : IO (List (String × ByteArray)) := do
  let path := s!"tests/slice0/{program}.con"
  let bytes ← IO.FS.readBinFile path
  let target := (policyTarget t).lcb
  let work := Driver.productionSSAWork
  let llvm ← IO.ofExcept ((Driver.loadRun .llvm
    (Driver.production (Driver.productionProfile .llvm target work)) route path bytes).mapError
    Concrete.Refusal.render)
  let lcb ← IO.ofExcept ((Driver.loadRun .lcb
    (Driver.production (Driver.productionProfile .lcb target work)) route path bytes).mapError
    Concrete.Refusal.render)
  let llvmPlan ← IO.ofExcept ((Native.llvmPlan policy stage llvm).mapError Concrete.Refusal.render)
  let lcbPlan ← IO.ofExcept ((Native.lcbPlan policy stage lcb).mapError Concrete.Refusal.render)
  let plans := [("llvm", llvmPlan), ("lcb", lcbPlan)]
  IO.FS.createDirAll stage
  if let .error r := ← (Native.runAccepted policy stage plans).run then
    fail s!"{path}: native build refused: {r.render}"
  return [("lcb", ← IO.FS.readBinFile (stage / "lcb.exe")),
    ("llvm", ← IO.FS.readBinFile (stage / "llvm.exe"))]

/-- The host's census target and pinned policy, if the host builds one. -/
def hostTarget : IO (Option (Target × NativePolicy.Policy)) := do
  let some name ← IO.getEnv "CONCRETE_NATIVE_TARGET"
    | fail "CONCRETE_NATIVE_TARGET is unset: run inside nix develop"
  let some t := targets.find? (·.name == name) | return none
  let some path ← IO.getEnv "CONCRETE_NATIVE_POLICY"
    | fail "CONCRETE_NATIVE_POLICY is unset: run inside nix develop"
  discard (IO.ofExcept (NativePolicy.storeRoot path))
  let policy ← IO.ofExcept (NativePolicy.decode (policyTarget t) (← IO.FS.readFile path))
  NativePolicy.verifyFiles policy
  return some (t, policy)

/-- Rebuild the host target's images and compare them with (or, under `--update`, write them
over) the committed ones. -/
def freshBuild (update : Bool) : IO Bool := do
  let some (t, policy) ← hostTarget
    | IO.println s!"skip fresh build: this host builds neither census target; the nix-package job of each target builds and compares its images"
      return true
  let work ← IO.FS.createTempDir
  let built ← (do
    let answer ← buildProgram t policy "answer" .checked (work / "answer")
    let trap ← buildProgram t policy "trap" .unchecked (work / "trap")
    pure (answer.map (fun (b, x) => (imageName "answer" b, x)) ++
      trap.map (fun (b, x) => (imageName "trap" b, x))))
  IO.FS.removeDirAll work
  let mut ok := true
  for (name, fresh) in built do
    let path := imageRoot / t.name / (name ++ ".exe")
    if update then
      IO.FS.writeBinFile path fresh
      IO.println s!"wrote {path} (sha256 {sha256 fresh})"
    else
      let committed ← IO.FS.readBinFile path
      if committed == fresh then IO.println s!"ok   {path} is the current tree's build"
      else
        IO.eprintln s!"FAIL {path} differs from the current tree's build: committed sha256 {sha256 committed}, built {sha256 fresh}; regenerate with --update"
        ok := false
  return ok

/-! ## Cross-check against llvm-objdump -/

/-- One instruction as objdump prints it. -/
structure ObjLine where
  address : Nat
  length : Nat
  mnemonic : String

def parseHex (s : String) : Option Nat :=
  s.foldl (fun acc c => acc.bind fun n =>
    if '0' ≤ c ∧ c ≤ '9' then some (16 * n + (c.toNat - '0'.toNat))
    else if 'a' ≤ c ∧ c ≤ 'f' then some (16 * n + (c.toNat - 'a'.toNat + 10))
    else none) (if s.isEmpty then none else some 0)

/-- x86 prefixes objdump prints as words before the mnemonic. -/
def prefixWords : List String := ["lock", "rep", "repe", "repne", "repz", "repnz", "data16", "cs", "ds",
  "es", "ss", "fs", "gs", "addr32", "notrack"]

/-- Parse `  <addr>: <bytes>\t<mnemonic>\t<operands>` lines; a `lock` line joins the next one. -/
def parseObjdump (t : Target) (text : String) : List ObjLine := Id.run do
  let mut out : Array ObjLine := #[]
  let mut pending : Option ObjLine := none
  for line in text.splitOn "\n" do
    unless line.startsWith " " do continue
    let [addrText, rest] := (line.splitOn ":").take 2 |>.map (·.trimAscii.toString) |> fun l =>
      if l.length = 2 then l else ["", ""] | continue
    let some address := parseHex addrText | continue
    let fields := (rest.splitOn "\t").map (·.trimAscii.toString)
    let byteField := fields.headD ""
    let words := (fields.drop 1).filter (!·.isEmpty)
    let length := match t with
      | .x86_64Linux => ((byteField.splitOn " ").filter (!·.isEmpty)).length
      | .aarch64Linux => 4
    let first := words.headD ""
    let mnemonic :=
      if prefixWords.contains first then
        match words.drop 1 with
        | next :: _ => if next.startsWith "%" || next.startsWith "(" then first else s!"{first} {next}"
        | [] => first
      else first
    let mnemonic := match t with
      | .aarch64Linux => if mnemonic.startsWith "b." then "b.cond" else mnemonic
      | .x86_64Linux => mnemonic
    let current : ObjLine := ⟨address, length, mnemonic⟩
    match pending with
    | some p =>
      out := out.push ⟨p.address, p.length + current.length, s!"{p.mnemonic} {current.mnemonic}"⟩
      pending := none
    | none =>
      if t == .x86_64Linux && mnemonic == "lock" && length == 1 then pending := some current
      else out := out.push current
  return out.toList

def isUnknownMnemonic (m : String) : Bool := m == "<unknown>" || m == "(bad)"

/-- AArch64 mnemonics that are only aliases of another instruction (Arm ARM, alias conditions):
a census form may print as one of these besides its base mnemonic. -/
def a64Aliases : List String := ["mov", "mvn", "tst", "cmp", "cmn", "neg", "negs", "ngc", "ngcs",
  "lsl", "lsr", "asr", "ror", "ubfx", "ubfiz", "sbfx", "sbfiz", "bfi", "bfxil", "bfc", "uxtb", "uxth",
  "sxtb", "sxth", "sxtw", "cset", "csetm", "cinc", "cinv", "cneg", "mul", "mneg", "smull", "umull",
  "smnegl", "umnegl", "nop", "yield", "wfe", "wfi", "sev", "sevl", "dc", "ic", "at", "tlbi",
  "stadd", "staddl", "stclr", "stset", "steor", "dgh", "csdb", "bti", "paciasp", "autiasp"]

/-- Cross-check one image's census with objdump's disassembly. Returns the form → mnemonics
observed, for the per-target functional check, or an error message. -/
def crossCheck (t : Target) (path : FilePath) (c : ImageCensus) :
    IO (Except String (List (String × String))) := do
  let some llvm ← IO.getEnv "CONCRETE_SLICE0_LLVM"
    | fail "CONCRETE_SLICE0_LLVM is unset: run inside nix develop"
  let out ← IO.Process.output { cmd := s!"{llvm}/llvm-objdump", args := #["-d", "-z", path.toString] }
  if out.exitCode != 0 then return .error s!"llvm-objdump failed on {path}: {out.stderr}"
  let lines := parseObjdump t out.stdout
  if lines.isEmpty then return .error s!"llvm-objdump printed no instructions for {path}"
  let byAddr : Std.HashMap Nat Insn := c.insns.foldl (fun m i => m.insert i.address i) {}
  let mut pairs : Array (String × String) := #[]
  for l in lines do
    let some i := byAddr[l.address]?
      | return .error s!"{path}: objdump has an instruction at {hex l.address} ({l.mnemonic}) where the census has no boundary"
    if i.length != l.length then
      return .error s!"{path}: at {hex l.address} objdump decodes {l.length} bytes ({l.mnemonic}), the census {i.length} ({i.form})"
    if i.known == isUnknownMnemonic l.mnemonic then
      return .error s!"{path}: at {hex l.address} objdump says {l.mnemonic}, the census {i.form} (known={i.known})"
    if (l.mnemonic == "udf") != (i.form == "udf") && t == .aarch64Linux then
      return .error s!"{path}: at {hex l.address} objdump says {l.mnemonic}, the census {i.form}"
    if i.known then pairs := pairs.push (i.form, l.mnemonic)
  return .ok pairs.toList

/-- No census form covers two instructions (see the module comment). -/
def formsFunctional (t : Target) (pairs : List (String × String)) : List String := Id.run do
  let mut byForm : Std.HashMap String (List String) := {}
  for (f, m) in pairs do
    let ms := byForm.getD f []
    unless ms.contains m do byForm := byForm.insert f (m :: ms)
  let mut bad : Array String := #[]
  for (f, ms) in byForm.toList do
    let bases := match t with
      | .x86_64Linux => ms
      | .aarch64Linux => ms.filter (!a64Aliases.contains ·)
    if 1 < bases.length then bad := bad.push s!"{f}: {", ".intercalate ms}"
  return bad.toList

/-! ## Rendering -/

/-- The ELF header and program-header table of an image. -/
def headerPrefix (bytes : ByteArray) : ByteArray :=
  let n := max 64 (readLE bytes 32 8 + readLE bytes 56 2 * 56)
  bytes.extract 0 n

/-- The hexadecimal literal of the little-endian number of `b`. -/
def leHex (b : List UInt8) : String :=
  let digits := (String.join (b.reverse.map fun x => hex2 x.toNat)).dropWhile (· == '0')
  "0x" ++ if digits.isEmpty then "0" else digits.toString

/-- The header prefix as an `LEBytes` literal: its little-endian number, written as a sum of
48-byte chunks so that no line is long. -/
def leLiteral (b : ByteArray) : String :=
  let bytes := b.toList
  let chunks := (List.range ((bytes.length + 47) / 48)).filterMap fun i =>
    let chunk := (bytes.drop (48 * i)).take 48
    if chunk.all (· == 0) && i ≠ 0 then none
    else
      let text := leHex chunk
      some (if i = 0 then text else s!"{text} * 2 ^ {384 * i}")
  s!"⟨{" +\n    ".intercalate chunks}, {b.size}⟩"

def renderNumber : Option Nat → String
  | some n => toString n
  | none => "unknown"

/-- An image's census text; fails on a reachable unknown instruction, a stray target or an
incomplete closure. -/
def renderImage (name : String) (bytes : ByteArray) (c : ImageCensus) : IO String := do
  let h := c.headers
  let tls := match h.tls with
    | none => "none"
    | some r => s!"vaddr={hex r.vaddr} filesz={hex r.filesz} memsz={hex r.memsz} align={hex r.align}"
  let mut out := s!"image {name} sha256={sha256 bytes} size={bytes.size} entry={hex h.entry} " ++
    s!"phoff={hex h.phoff} phnum={h.phnum} phdr={hex h.phdrAddress} tls={tls}\n"
  for s in h.segments do
    out := out ++ s!"  {Census.Segment.render s}\n"
  for code in c.code do
    let undecoded := (code.insns.filter (!·.known)).length
    let reach := code.insns.filter fun i => c.reach.reachable.contains i.address
    out := out ++ s!"  code vaddr={hex code.segment.address} bytes={code.segment.fileSize} " ++
      s!"instructions={code.insns.length} distinct={(tally (code.insns.map (·.form))).length} " ++
      s!"undecoded={undecoded} reachable={reach.length} " ++
      s!"reachable-distinct={(tally (reach.map (·.form))).length}\n"
  let r := c.reach
  let unknown := c.reachableInsns.filter (!·.known)
  unless unknown.isEmpty do
    fail s!"{name}: reachable instructions the decoder does not know: {", ".intercalate (unknown.map fun i => s!"{hex i.address} {i.form}")}"
  unless r.stray.isEmpty do
    fail s!"{name}: direct targets that are not instruction boundaries: {", ".intercalate (r.stray.map hex)}"
  unless r.incomplete.isEmpty do
    fail s!"{name}: the reachability closure ran out of its bound"
  out := out ++ s!"  reach roots={r.roots} indirect={r.indirect.length} syscalls={r.syscalls.length}\n"
  for i in r.indirect do
    out := out ++ s!"  indirect {hex i.address} {i.form}\n"
  for (a, n) in r.syscalls do
    out := out ++ s!"  syscall {hex a} nr={renderNumber n}\n"
  return out

/-- The census of one target, its fixture definitions, and the objdump form/mnemonic pairs. -/
def renderTarget (t : Target) : IO (String × String × List String) := do
  let mut text := s!"# Opcode census, {t.name} (ROADMAP R-0754). Generated by\n" ++
    "# `scripts/checks/compiler/native_image_census.lean --update`; the same program without\n" ++
    "# `--update` checks it. Code is read through Concrete.NativeImage.Elf64.parse's\n" ++
    "# instruction fetch. Swept: every file byte of every executable PT_LOAD segment. Reachable: from\n" ++
    "# the entry by direct flow, with address constants as roots (Concrete.NativeImage.Census).\n" ++
    s!"# `form` rows: swept counts in {" ".intercalate (images.map fun (p, b) => imageName p b)} and their total,\n" ++
    "# then reachable counts in the same order and their total, then the form.\n"
  let mut fixtures := ""
  let mut columns : List (List (String × Nat) × List (String × Nat)) := []
  let mut pairs : List (String × String) := []
  let mut errors : List String := []
  for (program, backend) in images do
    let name := imageName program backend
    let path := imageRoot / t.name / (name ++ ".exe")
    let bytes ← IO.FS.readBinFile path
    let c ← match census t bytes with
      | .ok c => pure c
      | .error e => fail s!"{path}: the ELF reader refuses the image: {repr e}"
    text := text ++ (← renderImage name bytes c)
    columns := columns ++ [(tally c.forms, tally (c.reachableInsns.map (·.form)))]
    match ← crossCheck t path c with
    | .ok ps => pairs := pairs ++ ps
    | .error e => errors := errors ++ [e]
    let pre := headerPrefix bytes
    let id := leanName t name
    fixtures := fixtures ++ s!"\n/-- `{path}`: its first {pre.size} bytes, as a little-endian number. -/\n" ++
      s!"def {id} : LEBytes := {leLiteral pre}\n\n" ++
      s!"def {id}Size : Nat := {bytes.size}\n"
  errors := errors ++ (formsFunctional t pairs).map fun e => s!"{t.name}: a census form covers objdump mnemonics {e}"
  let keys := (columns.flatMap fun (all, _) => all.map (·.1)).foldl (fun acc k => bump k acc) []
  let reachKeys := (columns.flatMap fun (_, reach) => reach.map (·.1)).foldl (fun acc k => bump k acc) []
  text := text ++ s!"forms distinct={keys.length} reachable={reachKeys.length}\n"
  for (k, _) in keys do
    let count (col : List (String × Nat)) := ((col.find? (·.1 == k)).map (·.2)).getD 0
    let all := columns.map fun (a, _) => count a
    let reach := columns.map fun (_, r) => count r
    text := text ++ "form\t" ++ "\t".intercalate (all.map toString) ++ s!"\t{all.foldl (· + ·) 0}\t" ++
      "\t".intercalate (reach.map toString) ++ s!"\t{reach.foldl (· + ·) 0}\t{k}\n"
  return (text, fixtures, errors)

def fixtureModule (defs : String) : String :=
  "import Concrete.NativeImage.Elf64\n\n/-!\n# Header prefixes of the committed slice-0 fixture images (generated)\n\n" ++
  "Generated by `scripts/checks/compiler/native_image_census.lean --update` from the images under\n" ++
  "`tests/golden/native_image/`; the same script, without `--update`, checks that this file is what\n" ++
  "those images give. Each definition is an image's ELF header and program-header table (its first\n" ++
  "`max 64 (e_phoff + 56 * e_phnum)` bytes), as `LEBytes`; `<name>Size` is the image's size in\n" ++
  "bytes.\n-/\n\nopen Concrete.NativeImage.Elf64\n\n" ++
  "namespace ConcreteChecks.NativeImage.Fixtures\n" ++ defs ++
  "\nend ConcreteChecks.NativeImage.Fixtures\n"

/-- Compare `expected` with the file at `path`, or write it under `--update`. -/
def settle (update : Bool) (path : FilePath) (expected : String) : IO Bool := do
  if update then
    IO.FS.writeFile path expected
    IO.println s!"wrote {path}"
    return true
  let actual ← try IO.FS.readFile path catch _ => pure ""
  if actual == expected then
    IO.println s!"ok   {path}"
    return true
  let a := actual.splitOn "\n"
  let e := expected.splitOn "\n"
  let firstDiff := (List.range (max a.length e.length)).find? fun i => a[i]? != e[i]?
  IO.eprintln s!"FAIL {path} differs from the images (first difference at line {(firstDiff.map (· + 1)).getD 0}):"
  if let some i := firstDiff then
    IO.eprintln s!"  committed: {(a[i]?).getD "<missing>"}"
    IO.eprintln s!"  expected:  {(e[i]?).getD "<missing>"}"
  IO.eprintln "  regenerate with --update if the change is intended, and review the diff"
  return false

/-! ## Controls -/

/-- The forms the x86-64 decoder gives a byte string at address 0. -/
def x86Forms (b : List Nat) : List String :=
  (X86_64.insns (fun i => b[i]?) 0 b.length).map (·.form)

def x86Length (b : List Nat) : Option Nat :=
  (X86_64.decode (fun i => b[i]?) 0).map (·.length)

/-- Decoder controls, each isolating one encoding rule. -/
def decoderControls : List (String × Bool) := [
  ("a bare REX prefix changes the form (setb %sil vs setb %dh)",
    x86Forms [0x40, 0x0f, 0x92, 0xc6] != x86Forms [0x0f, 0x92, 0xc6]),
  ("REX.B changes the form of 90 (xchg %r8d, %eax vs nop)", x86Forms [0x41, 0x90] != x86Forms [0x90]),
  ("REX.W takes precedence over 66 for an immediate (8-byte add $imm32, %rax)",
    x86Length [0x66, 0x48, 0x81, 0xc0, 1, 2, 3, 4] == some 8),
  ("66 without REX.W shortens the immediate", x86Length [0x66, 0x81, 0xc0, 1, 2] == some 5),
  ("an invalid x86-64 opcode is unknown", (X86_64.insns (fun i => [0x06][i]?) 0 1).all (!·.known)),
  ("an unallocated A64 word is unknown", (AArch64.insns (fun i => [0, 0, 0, 2][i]?) 0 4).all (!·.known)),
  ("an A64 hint needs op1 = 3 and Rt = 31", AArch64.classify 0xd503201f == some "hint CRm=0 op2=0" &&
    AArch64.classify 0xd500201f == none && AArch64.classify 0xd503201e == none),
  ("mov $0xe7, %eax sets the number", ((X86_64.decode (fun i => [0xb8, 0xe7, 0, 0, 0][i]?) 0).map (·.number)) ==
    some (.sets 0xe7)),
  ("movaps %xmm0, -0x30(%rbp) keeps the number (reg names xmm0, not rax)",
    ((X86_64.decode (fun i => [0x0f, 0x29, 0x45, 0xd0][i]?) 0).map (·.number)) == some .keeps),
  ("mov %eax, %edi does not keep the number (reg names rax)",
    ((X86_64.decode (fun i => [0x89, 0xc7][i]?) 0).map (·.number)) != some .keeps),
  ("mov w8, #0x5d sets the number", (AArch64.decode 0x52800ba8 0 []).number == .sets 0x5d)]

/-- The census controls on the first image of a target (see the module comment). -/
def imageControls (t : Target) : IO Bool := do
  let path := imageRoot / t.name / "answer-lcb.exe"
  let bytes ← IO.FS.readBinFile path
  let some c := (census t bytes).toOption
    | IO.eprintln s!"FAIL control: {path} is refused"; return false
  let some code := c.code.head?
    | IO.eprintln s!"FAIL control: {path} has no executable segment"; return false
  -- The first code byte on x86-64; the top byte of the first word (its class bits) on AArch64.
  let at_ := code.segment.fileOffset + (if t == .aarch64Linux then 3 else 0)
  let flipped := bytes.set! at_ (bytes.get! at_ ^^^ 0xff)
  let flippedOk := match census t flipped with
    | .ok c' => c'.forms != c.forms
    | .error _ => false
  let refused := match census t (bytes.set! 0 0) with
    | .error .badMagic => true
    | _ => false
  -- An unknown encoding at the entry (reachable by definition).
  let entryOffset := code.segment.fileOffset + (c.headers.entry - code.segment.address)
  let planted := match t with
    | .x86_64Linux => bytes.set! entryOffset 0x06
    | .aarch64Linux =>
      (((bytes.set! entryOffset 0).set! (entryOffset + 1) 0).set! (entryOffset + 2) 0).set!
        (entryOffset + 3) 2
  let plantedOk := match census t planted with
    | .ok c' => c'.reachableInsns.any fun i => !i.known && i.address == c.headers.entry
    | .error _ => false
  if flippedOk && refused && plantedOk then
    IO.println s!"ok   {t.name} controls: a flipped code byte changes the census; a broken magic number is refused; an unknown encoding at the entry is reported"
    return true
  IO.eprintln s!"FAIL {t.name} controls: flipped byte changed the census: {flippedOk}; broken magic refused: {refused}; planted unknown reported: {plantedOk}"
  return false

def main (args : List String) : IO UInt32 := do
  let update ← match args with
    | [] => pure false
    | ["--update"] => pure true
    | _ => fail "usage: native_image_census.lean [--update]"
  let mut ok := true
  for (label, passed) in decoderControls do
    if passed then IO.println s!"ok   decoder control: {label}"
    else
      IO.eprintln s!"FAIL decoder control: {label}"
      ok := false
  for t in targets do
    ok := (← imageControls t) && ok
  ok := (← freshBuild update) && ok
  let mut defs := ""
  for t in targets do
    let (text, fixtures, errors) ← renderTarget t
    defs := defs ++ fixtures
    if errors.isEmpty then IO.println s!"ok   {t.name}: the census agrees with llvm-objdump"
    else
      for e in errors do IO.eprintln s!"FAIL {e}"
      ok := false
    ok := (← settle update (imageRoot / s!"census-{t.name}.txt") text) && ok
  ok := (← settle update fixturePath (fixtureModule defs)) && ok
  return if ok then 0 else 1
