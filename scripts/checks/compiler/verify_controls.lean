import Concrete.Native.Receipt
import Concrete.Native.Build
import Concrete.Native.VerifyImage
import Concrete.Native.Library
import Concrete.NativeImage.CertificateFile
import Concrete.CheckAnswer

/-!
# Controls of `concrete verify` (R-0743 step 7d.4)

**Two modes, one set of controls** (owner, 2026-12-30, `docs/decisions.md`, "Kernel replay is a release
audit"). As written below the Lean kernel evaluates every term: `tests.sh audit`, nightly and for every
release. `verify_controls.lean --compiled …` runs the same publications, the same changes and the same
expected reasons through `concrete verify --compiled` and `concrete verify-image --compiled`, where
compiled code evaluates the terms: `tests.sh verify`, on every landing. In that mode each refusal names
compiled code where the text below says the kernel, and each accepted line must say that no kernel
checked it and must not start with `verified` or say that a kernel did (`accepted`, `imageControls`).

`verify_controls.lean CONCRETE PROJECT-ROOT SOURCE WORK` copies the source `SOURCE` (a canonical
project-relative path) and the root manifest, if any, from `PROJECT-ROOT` into a fresh project
under the absent directory `WORK`, publishes it with the `concrete` executable `CONCRETE`
(`concrete build … --backend lcb`, `--backend llvm`, and both backends, each into its own
directory), and runs `concrete verify` on each publication and on copies changed in exactly one
place. Each publication as built is accepted (exit 0, a `verified <backend>: the kernel checked …`
line per backend, whose `lcb` line says that the kernel checked the image exactly when the publication
holds `lcb.image-receipt`, `imageClause`). On `x86_64-linux`, whose own LCB image has no certificate, the
LCB publication is also built and accepted for `aarch64-linux`, where it has that receipt. Each change is refused (exit 1) with exactly one diagnostic on stderr and
nothing on stdout, the diagnostic of the one check it targets (`Verify.Refusal` for the kernel's
term, `Reproduce.check` for the reproduction, the inventory before either):

* the kernel's term: `lcb.exe`, and `llvm.exe`, with its last byte changed; the receipt verified for
  the same bytes at another path, and for other bytes (a trailing newline) at the same path;
  `lcb_body.s` with a newline appended (on `aarch64-macos`, where the kernel assembles the body, the
  kernel's assembly comparison; on Linux, where it does not, the body's recorded digest);
  `lcb_rt.s` with a newline appended; the certificate's profile with the BIR slot bound one past
  production; the certificate's tool pins made contradictory (the second pin names the first pin's
  invocation with its own, different, digest, and the profile lists both); the receipt verified
  against a library whose `Concrete/Native/Verify.olean` differs in one byte of a docstring (the
  same library unchanged is accepted from the same relocated tree);
* the reproduction: a wrong lowering, `lcb_rt.s` replaced by other assembly whose digest the
  receipt records; one tool pin's digest changed in the LLVM receipt; `runtime-premises.txt`
  emptied; the image's certificate record (`lcb.cert`, or `lcb.cert-refused` when the build wrote a
  note) with a newline appended, and the same record under the other outcome's name; the same two
  changes of the LCB image's image-validated receipt (`lcb.image-receipt`, or
  `lcb.image-receipt-refused`); the image's stack fact (`lcb.stack-fact`) with a newline appended;
* on `aarch64-linux`, the build itself: `lcb.cert` and `lcb.image-receipt` must be issued, for both
  selections that build the LCB image, and the note of a refusal in their place fails the run (the kernel's
  refusals of an altered image are the image census's, `native_image_census.lean --kernel`: here the
  kernel's term for the build and the reproduction refuse such a publication before its image is checked);
* the inventory: an extra file; the image's certificate record removed; the image-validated receipt
  or its note removed; the stack fact removed;
* the selection, before the publication is read: a source and a root manifest that `concrete build`
  refuses, each with the diagnostic of `concrete build`, which names the place as `PATH:LINE:COL`
  (`citedRefusal`), and the same manifest refused the same way by `concrete verify-image`;
* `concrete verify-image` on the aarch64-linux LCB publication (`imageControls`): accepted by the kernel;
  refused with its image, its certificate or its source changed, the certificate by the kernel alone;
* both backends' publication with `lcb.exe` changed: refused, and no `verified llvm` line printed
  for the backend checked before it;
* the library snapshot (`snapshotControl`, in this process): a library file replaced after
  `Library.snapshot` read it changes neither the manifest nor the environment imported from the
  copy, while the same file imported in place shows the change.

`verify_controls.lean --installed INSTALLED CONCRETE PROJECT-ROOT SOURCE WORK` runs instead the controls
of a publication made by another executable, the installed package's `concrete` (`installedControls`).
The installed CLI builds for its own platform only, and no other target than `aarch64-linux` has an image
certificate, so CI runs them in the `nix-package` job of `aarch64-linux`.

The rewritten receipts record the changed certificate, its recomputed digest, and the certificate
file is its encoding, so only the targeted check fails. Each verification runs the kernel on the
published terms: on `answer.con` on `x86_64-linux`, about 40 s and a peak of 8.4 GB for one
backend, and about 40 s more, at no higher peak, for an image. On `aarch64-macos` (`CONCRETE_NATIVE_TARGET=aarch64-darwin`) only
the subset whose outcome depends on the target runs, with the controls that do not run the kernel:
the LCB publication accepted, the substituted `lcb_body.s` refused by the kernel's assembly
comparison, the extra file, the three removed image records and the library snapshot. Every control runs on Linux. CI runs this file
on `x86_64-linux` and `aarch64-linux`, not on `aarch64-macos`, whose runners have 7 GB (R-0505 tracks
that job).
-/

open System Concrete Concrete.Evidence Concrete.Certificate Concrete.CheckAnswer

/-- Print `line` at once: a run stopped by its time limit loses what stdout still buffers. -/
def say (line : String) : IO Unit := do
  IO.println line
  (← IO.getStdout).flush

/-- Run `cmd args` in `cwd`, with the variables `env` set: its status, stdout and stderr. -/
def run (cmd : String) (args : Array String) (cwd : FilePath) (env : Array (String × Option String) := #[]) :
    IO (UInt32 × String × String) := do
  let out ← IO.Process.output { cmd, args, cwd, env }
  return (out.exitCode, out.stdout, out.stderr)

/-- Run `cmd args`, failing unless it exits 0. -/
def runOk (cmd : String) (args : Array String) (cwd : FilePath) : Check Unit := do
  let (code, out, err) ← run cmd args cwd
  require (code == 0) s!"{cmd} {args}: exit {code}\nstdout: {out}\nstderr: {err}"

/-- Copy every file of the directory `src` into the absent directory `dst`. -/
def copyDir (src dst : FilePath) : IO Unit := do
  IO.FS.createDir dst
  for entry in ← src.readDir do
    IO.FS.writeBinFile (dst / entry.fileName) (← IO.FS.readBinFile entry.path)

/-- The directory `dir` with `name` changed by `change`, copied to `dst`. -/
def changed (dir dst : FilePath) (name : String) (change : ByteArray → ByteArray) : IO FilePath := do
  copyDir dir dst
  IO.FS.writeBinFile (dst / name) (change (← IO.FS.readBinFile (dst / name)))
  return dst

/-- `bytes` with its last byte changed. -/
def flipLast (bytes : ByteArray) : ByteArray :=
  if bytes.size = 0 then bytes else bytes.set! (bytes.size - 1) (bytes.get! (bytes.size - 1) ^^^ 1)

/-- `bytes` with a newline appended. -/
def appendNewline (bytes : ByteArray) : ByteArray := bytes.push 10

/-- The publication `dir` of `backend` with its receipt changed by `change`, copied to `dst`: the
receipt records the changed certificate and its recomputed digest, and the certificate file is its
encoding. -/
def rerecorded (dir dst : FilePath) (backend : String) (change : Receipt → Check Receipt) :
    Check FilePath := do
  copyDir dir dst
  let some r := Records.receiptFile.readBounded Records.within
      (← IO.FS.readBinFile (dst / s!"{backend}.receipt")).data.toList
    | fail s!"the published {backend}.receipt does not decode"
  let r ← change r
  let some digest := Digest.shaList .preLinkCertificate (Wire.Canonical.encode r.certificate)
    | fail "the changed certificate has no digest"
  let r := { r with certificateDigest := digest }
  IO.FS.writeBinFile (dst / s!"{backend}.receipt") ⟨(Records.receiptFile.encode r).toArray⟩
  IO.FS.writeBinFile (dst / s!"{backend}.certificate") ⟨(Records.certificateFile.encode r.certificate).toArray⟩
  return dst

/-- The name of the image certificate record the publication `dir` of `backend` holds, and the name
of the other outcome. -/
def certificateNames (dir : FilePath) (backend : String) : IO (String × String) := do
  let issued ← (dir / Native.certificateName backend true).pathExists
  return (Native.certificateName backend issued, Native.certificateName backend !issued)

/-- The same two names for the LCB image's image-validated receipt. -/
def receiptNames (dir : FilePath) : IO (String × String) := do
  let issued ← (dir / Native.imageReceiptName true).pathExists
  return (Native.imageReceiptName issued, Native.imageReceiptName !issued)

/-- The LCB publication `dir` with its certificate changed by `change`. -/
def recertified (dir dst : FilePath) (change : PreLinkCertificate → Check PreLinkCertificate) :
    Check FilePath :=
  rerecorded dir dst "lcb" fun r => do return { r with certificate := ← change r.certificate }

/-- The certificate with its profile's BIR slot bound one past production. -/
def wideSlots (c : PreLinkCertificate) : Check PreLinkCertificate :=
  return { c with profile := { c.profile with maxBIRSlots := Driver.productionBIRSlots + 1 } }

/-- The certificate with its second pin naming the first pin's invocation with its own digest, which
differs from the first pin's, and its profile listing the pins' invocations. -/
def contradictory (c : PreLinkCertificate) : Check PreLinkCertificate := do
  let first :: second :: rest := c.tools | fail "the LCB receipt has fewer than two tool pins"
  require (first.binary ≠ second.binary) "the first two pins have the same digest"
  let tools := first :: ⟨first.invocation, second.binary⟩ :: rest
  return { c with tools, profile := { c.profile with tools := tools.map (·.invocation) } }

/-- The certificate with its first pin's digest changed in its first byte. -/
def otherToolDigest (c : PreLinkCertificate) : Check PreLinkCertificate := do
  let first :: rest := c.tools | fail "the receipt has no tool pin"
  let bytes := first.binary.bytes
  let changed := bytes.set! 0 (bytes.get! 0 ^^^ 1)
  if h : changed.size = digestWidth then
    return { c with tools := ⟨first.invocation, ⟨changed, h⟩⟩ :: rest }
  else fail "a tool digest is not a digest"

/-- The LCB publication `dir` with `lcb_rt.s` replaced by `assembly`, whose digest the receipt
records. -/
def relowered (dir dst : FilePath) (assembly : ByteArray) : Check FilePath := do
  let dst ← recertified dir dst fun c => do
    let .lcb l := c.inputs | fail "the LCB receipt records LLVM inputs"
    let some digest := Digest.shaList .assembly assembly.data.toList
      | fail "the assembly has no digest"
    return { c with inputs := .lcb { l with runtimeAssembly := digest } }
  IO.FS.writeBinFile (dst / "lcb_rt.s") assembly
  return dst

structure Setup where
  concrete : String
  project : FilePath
  source : String
  env : Array (String × Option String) := #[]
  /-- Compiled code evaluates the terms (`--compiled`), not the kernel. -/
  compiled : Bool := false

/-- The mode's option of `concrete verify` and `concrete verify-image`. -/
def Setup.option (s : Setup) : Array String := if s.compiled then #["--compiled"] else #[]

/-- Who a refusal says evaluated the term. -/
def Setup.evaluator (s : Setup) : String := if s.compiled then "compiled code" else "the kernel"

/-- `out` claims a kernel's check: a line starts `verified`, or says that the kernel checked something. -/
def claimsKernel (out : String) : Bool :=
  (out.splitOn "the kernel checked").length > 1 || (out.splitOn "\n").any (·.startsWith "verified")

/-- `concrete verify dir source`, run in `cwd` with the `concrete` executable `exe`. -/
def verify (s : Setup) (dir : FilePath) (source : String := s.source) (cwd : FilePath := s.project)
    (exe : String := s.concrete) : IO (UInt32 × String × String) :=
  run exe (#["verify"] ++ s.option ++ #[dir.toString, source]) cwd s.env

/-- What the `lcb` line of an accepted publication says of its image: that it was checked, and by whom, when
the publication holds `lcb.image-receipt`, and otherwise that it makes no claim of it. -/
def imageClause (s : Setup) (dir : FilePath) : IO String := do
  if s.compiled then
    return if ← (dir / Native.imageReceiptName true).pathExists then
      "; Concrete.Native.Verify.lcbImage evaluates to true of lcb.exe"
    else "; lcb.exe has no image-validated receipt, so no claim of the image was checked"
  if ← (dir / Native.imageReceiptName true).pathExists then
    return "; the kernel checked Concrete.Native.Verify.lcbImage = true of lcb.exe in "
  return "; lcb.exe has no image-validated receipt, so the kernel checked no claim of the image"

/-- `concrete verify` accepts, with one line for each backend that says who evaluated its term, and the
`lcb` line names the check of the image exactly when the publication claims one (`imageClause`). In
compiled mode no line claims a kernel's check (`claimsKernel`). -/
def accepted (s : Setup) (what : String) (backends : List String) (dir : FilePath)
    (exe : String := s.concrete) : Check Unit := do
  let (code, out, err) ← verify s dir (exe := exe)
  let lines := out.splitOn "\n" |>.filter (· ≠ "")
  let image ← imageClause s dir
  let head (backend : String) := if s.compiled then
      s!"checked {backend} in compiled code, not by the Lean kernel: Concrete.Native.Verify.{backend} evaluates to true; "
    else s!"verified {backend}: the kernel checked Concrete.Native.Verify.{backend} = true in "
  require (code == 0 && err.isEmpty && lines.length == backends.length && claimsKernel out != s.compiled &&
      (lines.zip backends).all fun (line, backend) =>
        line.startsWith (head backend) &&
          (line.splitOn image).length == (if backend == "lcb" then 2 else 1))
    s!"{what}: expected acceptance, got exit {code}\nstdout: {out}\nstderr: {err}"
  say s!"ok   {what}: accepted ({out.trimAscii})"

/-- `concrete verify` refuses with exactly `diagnostic` on stderr and nothing on stdout. -/
def refusedWith (s : Setup) (what diagnostic : String) (dir : FilePath) (source : String := s.source)
    (cwd : FilePath := s.project) (exe : String := s.concrete) : Check Unit := do
  let (code, out, err) ← verify s dir source cwd exe
  require (code == 1 && out.isEmpty && err == s!"verify refused: {diagnostic}\n")
    s!"{what}: expected exit 1 with 'verify refused: {diagnostic}', got exit {code}\nstdout: {out}\nstderr: {err}"
  say s!"ok   {what}: refused ({err.trimAscii})"

/-- The project `dir` with the manifest `manifest` and the source `SOURCE` holding `text`: `concrete
verify` of `publication` refuses `SOURCE` with exactly `diagnostic` on stderr, nothing on stdout and
exit status 1. -/
def citedRefusal (s : Setup) (what : String) (dir : FilePath) (manifest text diagnostic : String)
    (publication : FilePath) : Check Unit := do
  IO.FS.createDirAll ((dir / s.source).parent.getD dir)
  IO.FS.writeFile (dir / "Concrete.toml") manifest
  IO.FS.writeFile (dir / s.source) text
  let (code, out, err) ← verify s publication (cwd := dir)
  require (code == 1 && out.isEmpty && err == s!"{diagnostic}\n")
    s!"{what}: expected exit 1 with '{diagnostic}', got exit {code}\nstdout: {out}\nstderr: {err}"
  say s!"ok   {what}: refused ({err.trimAscii})"

/-- Refused at the term of `backend`, by the mode's evaluator, naming `reason`. -/
def refused (s : Setup) (what backend reason : String) (dir : FilePath) (source : String := s.source)
    (cwd : FilePath := s.project) (exe : String := s.concrete) : Check Unit :=
  refusedWith s what s!"{backend}: {s.evaluator} refused Concrete.Native.Verify.{backend} = true: {reason}"
    dir source cwd exe

/-- The LCB publication `dir` with its certificate's bound one larger: still a certificate the compiled
verifier accepts (`Native.ImageFiles.verify`), and not the one the image's bytes determine. -/
def widened (dir dst : FilePath) : Check FilePath := do
  let name := Native.certificateName "lcb" true
  let file ← match NativeImage.CertificateFile.parse (← IO.FS.readBinFile (dir / name)).data.toList with
    | .ok file => pure file
    | .error reason => fail s!"the published {name} does not read: {reason.render}"
  let certificate := { file.certificate with bound := file.certificate.bound + 1 }
  changed dir dst name fun _ => ⟨(NativeImage.CertificateFile.write { file with certificate }).toArray⟩

/-- **The controls of `concrete verify-image`** on the aarch64-linux LCB publication `dir`, whichever
executable made it: the kernel checks its image, and each of the same publication with its image, its
certificate or the source changed is refused. The compiled verifier names the changed image and source
first; it accepts the changed certificate (`widened`), which only the evaluation of `Verify.lcbImage`
refuses, by the kernel or, in compiled mode, by compiled code. -/
def imageControls (s : Setup) (what : String) (dir work : FilePath) : Check Unit := do
  let verifyImage (dir cwd : FilePath) := run s.concrete (#["verify-image"] ++ s.option ++
    #[s.source, (dir / "lcb.exe").toString, (dir / Native.certificateName "lcb" true).toString,
      (dir / "lcb.link.sha256").toString]) cwd
  let refused (change reason : String) (dir : FilePath) (cwd : FilePath := s.project) : Check Unit := do
    let (code, out, err) ← verifyImage dir cwd
    require (code == 1 && out.isEmpty && err == s!"concrete: {reason}\n")
      s!"verify-image of {what}, {change}: expected exit 1 with '{reason}', got exit {code}\nstdout: {out}\nstderr: {err}"
    say s!"ok   verify-image of {what}, {change}: refused ({err.trimAscii})"
  let certificate (reason : NativeImage.CertificateFile.Refusal) := s!"certificate refused: {reason.render}"
  let (code, out, err) ← verifyImage dir s.project
  let expected := if s.compiled then
      s!"{Native.compiledLine}; Concrete.Native.Verify.lcbImage evaluates to true of the image\n"
    else "verified; the kernel checked Concrete.Native.Verify.lcbImage = true of the image in "
  require (code == 0 && err.isEmpty && out.startsWith expected && claimsKernel out != s.compiled)
    s!"verify-image of {what}: expected acceptance by {s.evaluator}, got exit {code}\nstdout: {out}\nstderr: {err}"
  say s!"ok   verify-image of {what}: accepted ({out.trimAscii})"
  refused "its image changed" (certificate .inventory) (← changed dir (work / "image-exe") "lcb.exe" flipLast)
  refused "its certificate changed"
    (s!"the image: {s.evaluator} refused Concrete.Native.Verify.{if s.compiled then "lcbImage" else "imageDerived"} = " ++
      s!"true: {NativeImage.Receipt.Refusal.undetermined.render}")
    (← widened dir (work / "image-cert"))
  let other := work / "image-source"
  IO.FS.createDirAll ((other / s.source).parent.getD other)
  IO.FS.writeBinFile (other / s.source) (appendNewline (← IO.FS.readBinFile (s.project / s.source)))
  if ← (s.project / "Concrete.toml").pathExists then
    IO.FS.writeBinFile (other / "Concrete.toml") (← IO.FS.readBinFile (s.project / "Concrete.toml"))
  refused "its source changed" (certificate (.binding .source)) dir other

/-- `bytes` with the first occurrence of `needle` changed in its first byte. -/
def changeFirst (bytes : ByteArray) (needle : String) : Check ByteArray := do
  let n := needle.toUTF8
  let some at_ := (List.range (bytes.size + 1 - n.size)).find? fun i =>
      (List.range n.size).all fun j => bytes.get! (i + j) == n.get! j
    | fail s!"no occurrence of {needle}"
  return bytes.set! at_ (bytes.get! at_ ^^^ 0x20)

/-- A relocated copy of `concrete` whose library is a copy of the real one (`cp -R` of its
`lib/lean`: the importer resolves a module under the first search-path root holding its package
directory, `Library.searchPath`) with `Concrete/Native/Verify.olean` replaced by `verify`, and whose
packages are the real build's. -/
def relocated (concrete root tree : FilePath) (verify : ByteArray) : Check String := do
  let build := tree / ".lake" / "build"
  let packages := tree / ".lake" / "packages"
  IO.FS.createDirAll (build / "bin")
  IO.FS.createDirAll (build / "lib")
  IO.FS.createDirAll packages
  runOk "cp" #[concrete.toString, (build / "bin" / "concrete").toString] tree
  runOk "cp" #["-R", (root / ".lake" / "build" / "lib" / "lean").toString, (build / "lib" / "lean").toString] tree
  IO.FS.writeBinFile (build / "lib" / "lean" / "Concrete" / "Native" / "Verify.olean") verify
  for entry in ← (root / ".lake" / "packages").readDir do
    runOk "ln" #["-s", entry.path.toString, (packages / entry.fileName).toString] tree
  return (build / "bin" / "concrete").toString

/-- `bytes` with every occurrence of `needle` replaced by `replacement`, of the same length. -/
def replaceAll (bytes : ByteArray) (needle replacement : String) : Check ByteArray := do
  let n := needle.toUTF8
  let r := replacement.toUTF8
  require (n.size == r.size && n.size > 0) "the replacement does not have the needle's length"
  let mut out := bytes
  let mut found := false
  for i in List.range (bytes.size + 1 - n.size) do
    if (List.range n.size).all fun j => bytes.get! (i + j) == n.get! j then
      found := true
      for j in List.range n.size do out := out.set! (i + j) (r.get! j)
  require found s!"no occurrence of {needle}"
  return out

/-- The names of the constants of an imported environment, from their strings. -/
def constantNames (env : Lean.Environment) : List String :=
  env.constants.toList.map (·.1.toString)

/-- **The library snapshot** (`Library.snapshot`, `Library.importSnapshot`): a one-module library
`SnapshotProbe` (an axiom `snapshotOriginal`, compiled into `tree` with `lean`) is copied, and then
its `.olean` in `tree` is replaced by one naming the axiom `snapshotMutated_`, as a concurrent
rebuild could between the verifier's read and its import. The copy's manifest is the digest of the
bytes before the change, and the environment imported from the copy declares `snapshotOriginal`.
Importing from `tree` itself, as the verifier did before it copied its library, declares
`snapshotMutated_`. -/
def snapshotControl (work : FilePath) : Check Unit := do
  let tree := work / "snapshot-library"
  IO.FS.createDirAll tree
  let source := tree / "SnapshotProbe.lean"
  let olean := tree / "SnapshotProbe.olean"
  IO.FS.writeFile source "prelude\naxiom snapshotOriginal : Prop\n"
  runOk "lean" #["-R", tree.toString, "-o", olean.toString, source.toString] tree
  let (_, digest) ← NativePolicy.readWithDigest olean false
  let some hex := digest | fail "the probe's .olean has no digest"
  let copy ← Native.Library.snapshot [tree] `SnapshotProbe
  try
    IO.FS.writeBinFile olean (← replaceAll (← IO.FS.readBinFile olean) "snapshotOriginal" "snapshotMutated_")
    require (copy.manifest == s!"SnapshotProbe olean {hex}\n".toUTF8)
      s!"the copy's manifest is not the digest of the bytes read: {String.fromUTF8! copy.manifest}"
    let names := constantNames (← Native.Library.importSnapshot copy)
    require (names.contains "snapshotOriginal" && !names.contains "snapshotMutated_")
      s!"the environment imported from the copy is not the library read: {names}"
    let inPlace := constantNames (← Native.Library.importSnapshot { copy with dir := tree })
    require (inPlace.contains "snapshotMutated_")
      s!"the library changed in place does not declare snapshotMutated_: {inPlace}"
  finally
    IO.FS.removeDirAll copy.dir
  say "ok   a library file replaced after the verifier copied it changes neither its identity nor its import"

/-- **A publication of the installed compiler** (`--installed`, on `aarch64-linux`): `installed`, the
package's `concrete`, publishes the LCB image with `lcb.image-receipt`; `concrete verify` refuses the
publication, since its receipt records another executable; and `concrete verify-image`, which reads no
receipt, has the kernel check its image (`imageControls`). -/
def installedControls (s : Setup) (installed : String) (work : FilePath) : Check Unit := do
  let dir := work / "installed"
  runOk installed #["build", s.source, "-o", dir.toString, "--backend", "lcb"] s.project
  require (← (dir / Native.imageReceiptName true).pathExists)
    "the installed concrete issued no lcb.image-receipt: it must target aarch64-linux"
  refused s "the installed compiler's LCB publication" "lcb" "the receipt was recorded by another concrete executable" dir
  imageControls s "the installed compiler's LCB publication" dir work

def main (args : List String) : IO UInt32 := do
  let (compiled, args) := match args with
    | "--compiled" :: args => (true, args)
    | args => (false, args)
  let (installed, args) := match args with
    | "--installed" :: installed :: args => (some installed, args)
    | args => (none, args)
  let [concrete, root, source, work] := args
    | throw (IO.userError "expected [--compiled] [--installed INSTALLED] CONCRETE PROJECT-ROOT SOURCE WORK")
  let work ← do IO.FS.createDir work; IO.FS.realPath work
  let project := work / "project"
  IO.FS.createDirAll ((project / source).parent.getD project)
  IO.FS.writeBinFile (project / source) (← IO.FS.readBinFile (FilePath.mk root / source))
  if ← (FilePath.mk root / "Concrete.toml").pathExists then
    IO.FS.writeBinFile (project / "Concrete.toml") (← IO.FS.readBinFile (FilePath.mk root / "Concrete.toml"))
  let s : Setup := { concrete, project, source, compiled }
  if let some installed := installed then
    return ← check (installedControls s installed work)
  check do
    let concreteExe ← IO.FS.realPath concrete
    let some build := concreteExe.parent >>= (·.parent)
      | fail s!"cannot locate the build directory of {concrete}"
    let some repo := build.parent >>= (·.parent)
      | fail s!"cannot locate the checkout of {concrete}"
    for (dir, backend) in [("lcb", ["--backend", "lcb"]), ("llvm", ["--backend", "llvm"]), ("both", [])] do
      let (code, out, err) ← run concrete (#["build", source, "-o", (work / dir).toString] ++ backend.toArray) project
      require (code == 0) s!"concrete build into {dir}: exit {code}\nstdout: {out}\nstderr: {err}"
    let lcb := work / "lcb"
    let llvm := work / "llvm"
    let both := work / "both"
    let target := (← IO.getEnv "CONCRETE_NATIVE_TARGET").getD ""
    -- On aarch64-linux the checks of an LCB image must accept it: a note in a record's place fails.
    if target == "aarch64-linux" then
      for dir in [lcb, both] do
        for (record, note) in [(Native.certificateName "lcb" true, Native.certificateName "lcb" false),
            (Native.imageReceiptName true, Native.imageReceiptName false)] do
          unless ← (dir / record).pathExists do
            let reason ← if ← (dir / note).pathExists then IO.FS.readFile (dir / note) else pure "no record of either outcome"
            fail s!"concrete build on aarch64-linux issued no {record} in {dir}: {reason}"
      say "ok   aarch64-linux: lcb.cert and lcb.image-receipt issued"
      imageControls s "the LCB publication" lcb work
    -- On x86_64-linux, whose own image has no certificate, the same commands at the aarch64-linux target,
    -- whose freestanding link needs no target libc: the publication must hold an image-validated receipt,
    -- and the kernel must check its image.
    if target == "x86_64-linux" then
      let some policy ← IO.getEnv "CONCRETE_NATIVE_POLICY_AARCH64_LINUX"
        | fail "CONCRETE_NATIVE_POLICY_AARCH64_LINUX is unset: run inside nix develop"
      let cross : Setup := { s with env := #[("CONCRETE_NATIVE_TARGET", some "aarch64-linux"),
        ("CONCRETE_NATIVE_POLICY", some policy)] }
      let arm := work / "lcb-aarch64-linux"
      let (code, out, err) ← run concrete #["build", source, "-o", arm.toString, "--backend", "lcb"] project cross.env
      require (code == 0) s!"concrete build for aarch64-linux: exit {code}\nstdout: {out}\nstderr: {err}"
      require (← (arm / Native.imageReceiptName true).pathExists)
        "concrete build for aarch64-linux issued no lcb.image-receipt"
      accepted cross "the LCB publication for aarch64-linux" ["lcb"] arm
      imageControls s "the LCB publication for aarch64-linux" arm work
    snapshotControl work
    -- On aarch64-macos (a peak of about 8.4 GB per `concrete verify` on x86-64) only the subset
    -- whose outcome depends on the target runs: the LCB publication, whose body the kernel assembles
    -- there, the substituted body, and the inventory and library-snapshot controls, which do not run
    -- the kernel. Every control runs on Linux.
    let full := target != "aarch64-darwin"
    accepted s "the LCB publication" ["lcb"] lcb
    -- The body: the kernel assembles it on aarch64-macos only (`Replay.kernelBody`).
    let bodyReason := if target == "aarch64-darwin" then "the published lcb_body.s is not the assembly of the run"
      else "the published lcb_body.s does not have the receipt's body-assembly digest"
    refused s "a substituted lcb_body.s" "lcb" bodyReason
      (← changed lcb (work / "lcb-body") "lcb_body.s" appendNewline)
    -- The inventory: an extra file, refused before the kernel runs.
    let extra ← changed lcb (work / "lcb-extra") "lcb.receipt" id
    IO.FS.writeFile (extra / "extra.txt") "extra\n"
    refusedWith s "an extra file" s!"{extra} is not the published inventory of its receipts' backends" extra
    -- The selection's refusals, rendered against the source and the manifest it read.
    let pin := "language-rules-version = \"0.1\"\n"
    citedRefusal s "a source the selection refuses" (work / "refused-source") pin
      "fn main() -> u8 {\n  return missing;\n}\n"
      s!"CORE-CHECK: checker refusal: unknown local 'missing' at byte 27 [rule ConcreteSpec.Core.Slice0Rules.LocalBound@1, {source}:2:10, bytes 27..34]"
      lcb
    citedRefusal s "a manifest the selection refuses" (work / "refused-manifest") (pin ++ "[nope]\n")
      "fn main() -> u8 { return 42; }\n"
      "MANIFEST-KEY: Concrete.toml has unknown table '[nope]' [rule ConcreteSpec.Project.Manifest.SchemaItemKnown@4, Concrete.toml:2:2, bytes 32..36]"
      lcb
    -- `concrete verify-image` in the same project: the same manifest refusal, located the same way,
    -- before it reads the image.
    let refusedImage ← IO.Process.output
      { cmd := s.concrete, args := #["verify-image"] ++ s.option ++ #[source, "absent", "absent", "absent"],
        cwd := some (work / "refused-manifest") }
    require (refusedImage.exitCode == 1 && refusedImage.stdout.isEmpty && refusedImage.stderr ==
        "MANIFEST-KEY: Concrete.toml has unknown table '[nope]' [rule ConcreteSpec.Project.Manifest.SchemaItemKnown@4, Concrete.toml:2:2, bytes 32..36]\n")
      s!"verify-image of a project whose manifest is refused: exit {refusedImage.exitCode}\nstdout: {refusedImage.stdout}\nstderr: {refusedImage.stderr}"
    say "ok   verify-image names the place of a manifest refusal"
    -- The inventory: one image record missing, refused before the kernel runs.
    let records := [← certificateNames lcb "lcb", ← receiptNames lcb]
    for record in "lcb.stack-fact" :: records.map (·.1) do
      let bare ← changed lcb (work / s!"lcb-no-{record}") record id
      IO.FS.removeFile (bare / record)
      refusedWith s s!"a missing {record}" s!"{bare} is not the published inventory of its receipts' backends" bare
    if full then
      accepted s "the LLVM publication" ["llvm"] llvm
      accepted s "both backends' publication" ["llvm", "lcb"] both
      -- The kernel's term.
      refused s "a tampered lcb.exe" "lcb" "the published executable does not have the receipt's executable digest"
        (← changed lcb (work / "lcb-exe") "lcb.exe" flipLast)
      refused s "a tampered llvm.exe" "llvm" "the published executable does not have the receipt's executable digest"
        (← changed llvm (work / "llvm-exe") "llvm.exe" flipLast)
      -- Another source: the same bytes at another path of the project.
      let sourcePath := FilePath.mk source
      let other := ((sourcePath.parent.map (· / s!"other-{sourcePath.fileName.getD source}")).getD
        (FilePath.mk s!"other-{source}")).toString
      IO.FS.writeBinFile (project / other) (← IO.FS.readBinFile (project / source))
      refused s "the receipt verified for the same bytes at another path" "lcb"
        "the receipt was recorded for another source" lcb (source := other)
      -- Another source: other bytes at the same path, in a copy of the project.
      let otherProject := work / "other-project"
      IO.FS.createDirAll ((otherProject / source).parent.getD otherProject)
      IO.FS.writeBinFile (otherProject / source) (appendNewline (← IO.FS.readBinFile (project / source)))
      if ← (project / "Concrete.toml").pathExists then
        IO.FS.writeBinFile (otherProject / "Concrete.toml") (← IO.FS.readBinFile (project / "Concrete.toml"))
      refused s "the receipt verified for other bytes at the same path" "lcb"
        "the receipt was recorded for another source" lcb (cwd := otherProject)
      refused s "a substituted lcb_rt.s" "lcb" "the published lcb_rt.s does not have the receipt's runtime-assembly digest"
        (← changed lcb (work / "lcb-rt") "lcb_rt.s" appendNewline)
      refused s "a receipt whose profile is not production" "lcb"
        "the receipt's profile is not the production profile" (← recertified lcb (work / "lcb-profile") wideSlots)
      refused s "contradictory tool pins" "lcb"
        "the receipt's tool pins are not one pin for each handoff role of the backend's plan, in order"
        (← recertified lcb (work / "lcb-pins") contradictory)
      -- The library: a relocated copy of the executable with the real library, then with one byte of a
      -- docstring changed in `Concrete/Native/Verify.olean`.
      let olean ← IO.FS.readBinFile (repo / ".lake" / "build" / "lib" / "lean" / "Concrete" / "Native" / "Verify.olean")
      let same ← relocated concreteExe repo (work / "library-same") olean
      accepted s "the LLVM publication verified from a relocated copy of the library" ["llvm"] llvm (exe := same)
      let other ← relocated concreteExe repo (work / "library-other")
        (← changeFirst olean "The width of a chunk of bytes handed to the kernel")
      refused s "the receipt verified against another library" "llvm"
        "the receipt was recorded with another library than the verifier's" llvm (exe := other)
      -- The reproduction.
      let rt ← IO.FS.readBinFile (lcb / "lcb_rt.s")
      refusedWith s "a wrong lowering whose digest the receipt records"
        "lcb: the published lcb_rt.s is not the bytes the verifier derives for it"
        (← relowered lcb (work / "lcb-lowering") (rt ++ "\n.text\n".toUTF8))
      refusedWith s "one tool pin's digest changed in the LLVM receipt"
        "llvm: the llvm receipt's tool pins are not the loaded policy's pins of the plan"
        (← rerecorded llvm (work / "llvm-tool") "llvm" fun r => do
          return { r with certificate := ← otherToolDigest r.certificate })
      refusedWith s "an emptied runtime-premises.txt"
        "llvm: the published runtime-premises.txt is not the runtime premise receipt"
        (← changed llvm (work / "llvm-premises") "runtime-premises.txt" fun _ => .empty)
      refusedWith s "a changed lcb.stack-fact"
        "lcb: the published lcb.stack-fact is not the image record the verifier derives"
        (← changed lcb (work / "lcb-changed-stack-fact") "lcb.stack-fact" appendNewline)
      for (record, otherRecord) in records do
        refusedWith s s!"a changed {record}"
          s!"lcb: the published {record} is not the image record the verifier derives"
          (← changed lcb (work / s!"lcb-changed-{record}") record appendNewline)
        let renamed ← changed lcb (work / s!"lcb-renamed-{record}") record id
        IO.FS.rename (renamed / record) (renamed / otherRecord)
        refusedWith s s!"the {record} published as {otherRecord}"
          s!"lcb: the published {record} is not the image record the verifier derives" renamed
      -- Both backends: the LLVM backend, checked first, passes; the LCB executable does not.
      refused s "both backends' publication with a tampered lcb.exe" "lcb"
        "the published executable does not have the receipt's executable digest"
        (← changed both (work / "both-exe") "lcb.exe" flipLast)
    else
      say "skip the controls that run on Linux only (aarch64-macos runs the subset above)"
