import Concrete.Native.Receipt
import Concrete.CheckAnswer

/-!
# Controls of `concrete verify` (R-0743 step 7d.4)

`verify_controls.lean CONCRETE PROJECT-ROOT SOURCE WORK` copies the source `SOURCE` (a canonical
project-relative path) and the root manifest, if any, from `PROJECT-ROOT` into a fresh project
under the absent directory `WORK`, publishes it with the `concrete` executable `CONCRETE`
(`concrete build … --backend lcb` and `--backend llvm`, each into its own directory), and runs
`concrete verify` on each publication and on copies changed in exactly one place:

* each publication as built: accepted (exit 0, `verified <backend>: the kernel checked …`);
* `lcb.exe`, and `llvm.exe`, with its last byte changed;
* the receipt verified for another source: the same bytes at another path, and other bytes (a
  trailing newline) at the same path;
* `lcb_body.s`, and `lcb_rt.s`, with a newline appended;
* the certificate's profile with the BIR slot bound one past production (the receipt and the
  certificate file rewritten together, with the recomputed certificate digest);
* the certificate's tool pins made contradictory: the second pin names the first pin's invocation,
  with its own digest, and the profile lists both (so the pins and the profile's invocations still
  agree); rewritten the same way;
* an extra file in the publication.

Each refusal must exit 1 with `verify refused: <backend>: the kernel refused
Concrete.Native.Verify.<backend> = true: <reason>` on stderr, where `<reason>` names the changed
check (the compiled diagnosis, `Verify.Refusal`); the extra file is refused before the kernel runs.
Each verification runs the kernel on the published term: about a minute and 9 GB on `answer.con`.
-/

open System Concrete Concrete.Evidence Concrete.Certificate Concrete.CheckAnswer

/-- Run `cmd args` in `cwd`: its status, stdout and stderr. -/
def run (cmd : String) (args : Array String) (cwd : FilePath) : IO (UInt32 × String × String) := do
  let out ← IO.Process.output { cmd, args, cwd }
  return (out.exitCode, out.stdout, out.stderr)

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

/-- The LCB publication `dir` with its certificate changed by `change`, copied to `dst`: the
receipt records the changed certificate and its digest, and the certificate file is its encoding. -/
def recertified (dir dst : FilePath) (change : PreLinkCertificate → PreLinkCertificate) :
    Check FilePath := do
  copyDir dir dst
  let some r := Records.receiptFile.readBounded Records.within
      (← IO.FS.readBinFile (dst / "lcb.receipt")).data.toList
    | fail "the published lcb.receipt does not decode"
  let c := change r.certificate
  let some digest := Digest.shaList .preLinkCertificate (Wire.Canonical.encode c)
    | fail "the changed certificate has no digest"
  let r' := { r with certificate := c, certificateDigest := digest }
  IO.FS.writeBinFile (dst / "lcb.receipt") ⟨(Records.receiptFile.encode r').toArray⟩
  IO.FS.writeBinFile (dst / "lcb.certificate") ⟨(Records.certificateFile.encode c).toArray⟩
  return dst

/-- The certificate with its profile's BIR slot bound one past production. -/
def wideSlots (c : PreLinkCertificate) : PreLinkCertificate :=
  { c with profile := { c.profile with maxBIRSlots := Driver.productionBIRSlots + 1 } }

/-- The certificate with its second pin naming the first pin's invocation, with its own digest, and
its profile listing the pins' invocations. -/
def contradictory (c : PreLinkCertificate) : PreLinkCertificate :=
  let tools := match c.tools with
    | first :: second :: rest => first :: ⟨first.invocation, second.binary⟩ :: rest
    | tools => tools
  { c with tools, profile := { c.profile with tools := tools.map (·.invocation) } }

structure Setup where
  concrete : String
  project : FilePath
  source : String

/-- `concrete verify dir source`, run in `cwd`. -/
def verify (s : Setup) (dir : FilePath) (source : String := s.source) (cwd : FilePath := s.project) :
    IO (UInt32 × String × String) :=
  run s.concrete #["verify", dir.toString, source] cwd

def accepted (s : Setup) (what : String) (backend : String) (dir : FilePath) : Check Unit := do
  let (code, out, err) ← verify s dir
  require (code == 0 && (out.splitOn s!"verified {backend}: the kernel checked").length == 2)
    s!"{what}: expected acceptance, got exit {code}\nstdout: {out}\nstderr: {err}"
  IO.println s!"ok   {what}: accepted ({out.trimAscii})"

def refused (s : Setup) (what backend reason : String) (dir : FilePath) (source : String := s.source)
    (cwd : FilePath := s.project) : Check Unit := do
  let (code, out, err) ← verify s dir source cwd
  let expected := s!"verify refused: {backend}: the kernel refused Concrete.Native.Verify.{backend} = true: "
  require (code == 1 && err.startsWith expected && (err.splitOn reason).length ≥ 2)
    s!"{what}: expected the kernel's refusal naming '{reason}', got exit {code}\nstdout: {out}\nstderr: {err}"
  IO.println s!"ok   {what}: refused ({err.trimAscii})"

def main (args : List String) : IO UInt32 := do
  let [concrete, root, source, work] := args
    | throw (IO.userError "expected CONCRETE PROJECT-ROOT SOURCE WORK")
  let work ← do IO.FS.createDir work; IO.FS.realPath work
  let project := work / "project"
  IO.FS.createDirAll ((project / source).parent.getD project)
  IO.FS.writeBinFile (project / source) (← IO.FS.readBinFile (FilePath.mk root / source))
  if ← (FilePath.mk root / "Concrete.toml").pathExists then
    IO.FS.writeBinFile (project / "Concrete.toml") (← IO.FS.readBinFile (FilePath.mk root / "Concrete.toml"))
  let s : Setup := ⟨concrete, project, source⟩
  check do
    for backend in ["lcb", "llvm"] do
      let (code, out, err) ← run concrete #["build", source, "-o", (work / backend).toString,
        "--backend", backend] project
      require (code == 0) s!"concrete build --backend {backend}: exit {code}\nstdout: {out}\nstderr: {err}"
    let lcb := work / "lcb"
    let llvm := work / "llvm"
    accepted s "the LCB publication" "lcb" lcb
    accepted s "the LLVM publication" "llvm" llvm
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
    refused s "a substituted lcb_body.s" "lcb" "lcb_body.s"
      (← changed lcb (work / "lcb-body") "lcb_body.s" appendNewline)
    refused s "a substituted lcb_rt.s" "lcb" "lcb_rt.s does not have the receipt's runtime-assembly digest"
      (← changed lcb (work / "lcb-rt") "lcb_rt.s" appendNewline)
    refused s "a receipt whose profile is not production" "lcb"
      "the receipt's profile is not the production profile" (← recertified lcb (work / "lcb-profile") wideSlots)
    refused s "contradictory tool pins" "lcb"
      "the receipt's tool pins are not one pin for each handoff role of the backend's plan, in order"
      (← recertified lcb (work / "lcb-pins") contradictory)
    -- An extra file: refused before the kernel runs.
    let extra ← changed lcb (work / "lcb-extra") "lcb.receipt" id
    IO.FS.writeFile (extra / "extra.txt") "extra\n"
    let (code, out, err) ← verify s extra
    require (code == 1 && err == s!"verify refused: {extra} is not the published inventory of its receipts' backends\n")
      s!"an extra file: expected the inventory refusal, got exit {code}\nstdout: {out}\nstderr: {err}"
    IO.println s!"ok   an extra file: refused ({err.trimAscii})"
