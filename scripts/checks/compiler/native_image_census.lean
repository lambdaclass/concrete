import Concrete.NativeImage.Census
import ConcreteChecks.NativeImage.Corpus
import Concrete.Native.Reproduce
import Concrete.Native.VerifyImage
import Concrete.Native.LcbImageCommand
import Concrete.Native.Library
import Concrete.NativeImage.Arm64Svc
import Concrete.CheckAnswer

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
    $D/.lake/build/bin/native-image-census --kernel                        # the kernel-path controls
    $D/.lake/build/bin/native-image-census --kernel bindings unchecked     # one image's kernel cost

For each committed slice-0 fixture image under `tests/golden/native_image/<target>/` it parses the
image with the proved ELF64 reader (`Concrete.NativeImage.Elf64.parse`), renders its program
headers and its census (`Concrete.NativeImage.Census`: the encoding forms of the swept and of the
reachable code, the reachable indirect transfers and system calls), and compares the result with
`tests/golden/native_image/census-<target>.txt`. It also renders each whole image as a compact `LEBytes` literal in
`ConcreteChecks/NativeImage/Fixtures.lean`, which the kernel-checked reader, fetch and entry-state
controls read, and requires that file to match. Fails closed: a refused or missing image, a reachable instruction
the decoder does not know, a stray address (one the closure follows that is not a swept
instruction address), an incomplete closure and any difference fail.

**The images are the ones the current tree builds.** By the host's `CONCRETE_NATIVE_TARGET` (set
by `nix develop`), the check rebuilds the four images of each target `builtTargets` selects (both
targets on an `x86_64-linux` host, only aarch64-linux on an `aarch64-linux` host, none on another
host) from
`tests/slice0/answer.con` (checked route) and `tests/slice0/trap.con` (unchecked route) the way
`concrete build` does: the registered backend outputs (`Driver.loadRun` at the production
profile, as the Nix package's fixtures are emitted) through the native plans (`Native.llvmPlan`,
`Native.lcbPlan`) run by the build runner (`Native.runAccepted`) under the target's pinned policy
(`CONCRETE_NATIVE_POLICY` for x86-64; `CONCRETE_NATIVE_POLICY_AARCH64_LINUX` for aarch64, which
must be the freestanding policy; `builtTargets`), and requires them byte-identical to the committed images. `--update`
writes the rebuilt images first. A target's images this host does not rebuild are compared with a
fresh native build by the Nix package check of that target (`nix/QualifyPolicy.lean`, the `nix-package` CI job).

**The production image records on the real builds** (`receiptControls`). On a host that rebuilds the
aarch64-linux images, the check also builds `tests/slice0/zero.con` (checked route), requires each
accepted LCB trace to record the image its build wrote, and runs the functions `concrete build` and
`concrete verify` run for a built image: the records (`Native.imageRecordsOf`: the detached
certificate and the image-validated receipt, or the note of why there is none), and their
comparison with a publication (`Native.Reproduce.checkImageRecords`). It requires:

- a certificate and an image-validated receipt for `answer`, `zero` and, on the unchecked route,
  `trap`; and the compiled `verify-image` (`Native.ImageFiles.verify`) to accept each certificate with the build's own
  inventory and route, and to refuse it at the route where the other route is claimed;
- the records of `answer` to be refused with the receipt of `zero` (stale), and with one byte of the
  receipt, or of the certificate, changed;
- no receipt, with the reason, for a trace whose linker output is replaced. The plan's trace check
  accepts each replacement: the linker is an opaque tool (`P_build_orchestration`). `zero` linking the
  `answer` image and `answer` linking the `trap` image have no certificate (their observation is
  another program's). `answer` linking its image with `concrete_body`'s symbol renamed, or with a
  branch back into the body, has a certificate, and the O-IW checks alone refuse it.

**The kernel's check of the production images** (`--kernel`, `kernelControls`). On a host that rebuilds the
aarch64-linux images, the kernel checks `Native.Verify.lcbImage` of real builds through the function
`concrete verify` calls (`Native.LcbImageCommand.check`), in the library that command imports. It requires
the kernel to check the published images of `answer` (checked route) and `trap` (unchecked route), and to
refuse, naming the piece, the `answer` image:

- with LLVM's `write_all` in the place of LCB's, which the run does not reach, an inventory that names it
  `llvm.exe` and the certificate `CertificateFile.issue` writes for it: every other part of the term
  accepts it (`termParts`, in compiled code), so the backend alone refuses it;
- with a planted system call (no certificate is determined), with altered runtime bytes off the executed
  path (the checker refuses it) and without a `concrete_body` symbol (no call site), each with a
  certificate file and an inventory written for the altered image, so no digest is wrong;
- for `zero.con` as the source, with a certificate file that names that source: the observation differs;
- with its own certificate's bound, or window, enlarged, which the checker accepts: the certificate is not
  the one the bytes determine;
- with the project's stack limit one byte below the image's demand, in a manifest the certificate file
  names: the claim's budget is that limit (at the demand itself the kernel checks the image);
- with altered runtime bytes and every value compiled code computed for the accepted build (its certificate,
  digests, call site, word and table): the compiled path's acceptance does not make the kernel's.

**The stack policy on the real builds** (`stackControls`). On the same host, for both backends of
`answer` and `trap`, the publication `concrete build` runs (`Native.buildIntoWith`, whose transaction
links in its own stage and publishes or cleans up) publishes at a limit equal to the image's bound and at
the largest limit, refuses one byte below the bound with the bound, and refuses at the largest limit an
image the checker does not accept (the linked image with its ELF magic damaged, `damaged`). After each
refusal neither the destination nor a stage exists. On the LCB builds the image's records at the bound have
the image-validated receipt and one byte below do not, since the image claim's budget is the limit; and
`concrete verify`'s check of the records (`Native.Reproduce.checkImageRecords`) accepts those at the
bound and refuses those one byte below for the stack policy alone.

**The decoders are cross-checked against `llvm-objdump`** (`$CONCRETE_SLICE0_LLVM/llvm-objdump`,
LLVM 21, pinned by `nix develop`; run as a subprocess here, in a test, never by the compiler).
Inside the executable sections objdump disassembles (`llvm-objdump -h`), the census's addresses,
lengths and known/unknown classification agree with the parsed `llvm-objdump -d -z` output (each
parsed AArch64 row is taken as 4 bytes), and on AArch64 the `udf` form agrees with objdump's `udf`. The census also decodes the file bytes of executable
segments outside those sections, which objdump does not print; none of them may be reachable. A
form whose words in an image objdump prints with mnemonics of two instructions is refused: on x86-64
each form may have only one objdump mnemonic, and on AArch64 all of a form's mnemonics must name one
instruction once each alias is read as the instructions it is an alias of (`a64Bases`; objdump
prints aliases such as `mov` for `orr`/`movz`, and LLVM 21 still prints some, such as `mov`, `lsr`
and `sxtw`, under `-M no-aliases`). The check sees mnemonics only, so a form can still cover two
instructions that print with one mnemonic: on AArch64 `fcmp s0, s0` and `fcmp s0, #0.0` share a
form and pass (`Census.AArch64`'s header).

Controls run first, on altered copies of a real image of each target, and require the failure:
a flipped code byte changes the census, a broken magic number is refused, an unknown encoding
planted at a reachable address is reported unknown, and the objdump cross-check refuses a census
instruction planted inside `.text` off objdump's boundaries and a reachable one planted outside the
executable sections (an unreached one there passes). Decoder controls (`decoderControls`) each
isolate one encoding rule: the form or length changes of `REX`, `REX.B`, `REX.X`, `REX.W` and `66`;
truncated displacements; unallocated A64 words; and the number-register effects of the instructions
the system-call number analysis must not misread (`mov`/`xor` of `eax` and `ax`, `ah`, `rdtscp`,
`getsec`).
-/

open Concrete.NativeImage Concrete.NativeImage.Census Concrete.NativeImage.Elf64 System
open Concrete Concrete.Backend
open ConcreteChecks.NativeImage.Corpus (imageRoot images imageName sha256)

def fixturePath : FilePath := "ConcreteChecks/NativeImage/Fixtures.lean"
def targets : List Target := [.x86_64Linux, .aarch64Linux]

def leanName (t : Target) (image : String) : String :=
  let tn := match t with | .x86_64Linux => "x86_64Linux" | .aarch64Linux => "aarch64Linux"
  tn ++ "_" ++ image.replace "-" "_"

def fail {α : Type} (message : String) : IO α := throw (IO.userError message)

/-! ## Fresh build of the current tree -/

def policyTarget : Target → NativePolicy.Target
  | .x86_64Linux => .x86Linux
  | .aarch64Linux => .armLinux

/-- One program built in its stage directory: the selection `concrete build` makes of it on its
route, its two images and the two builds the runner accepted (their plans and traces). -/
structure Built where
  selection : Driver.Selection
  stage : FilePath
  images : List (String × ByteArray)
  lcb : Native.AcceptedBuild
  llvm : Native.AcceptedBuild

/-- A refusal that reports an unusable file or tool, not the program or its image. -/
def toolFailure (refusal : Concrete.Refusal) : Bool := refusal.code == "TOOL-FAILURE"

/-- What the compiler returned on the program at `path`. Its refusal is the census's verdict
(`CheckAnswer.accepted`); a tool's failure is not. -/
def accepted {α : Type} (path : String) (result : Except Concrete.Refusal α) : CheckAnswer.Check α :=
  CheckAnswer.accepted path Concrete.Refusal.render result (tool := toolFailure)

/-- The selection `concrete build` makes of the program at `path` on `route`, under the project manifest
`manifest` or none: both outputs at the production profile the manifest gives, and the LCB body. -/
def selectionOf (target : LCB.Target) (route : Interfaces.Route) (path : String)
    (manifest : Option ByteArray := none) : CheckAnswer.Check Driver.Selection := do
  let loaded ← accepted path (Driver.BuildBytes.load ⟨path.toUTF8, manifest, ← IO.FS.readBinFile path⟩)
  let output (backend : Interfaces.BackendKind) :=
    accepted path ((Driver.run (Driver.production (Driver.productionProfile backend target
      (Driver.ssaWorkOf loaded.resolution.settings) (Driver.imageStackBytesOf loaded.resolution.settings))) route
      loaded.input.stageSource).mapError (Driver.Failure.toRefusal backend))
  let llvm ← output .llvm
  let lcb ← output .lcb
  let body ← match h : Backend.EmitLCB.assemble lcb with
    | .ok body => pure (⟨body, h⟩ : {body : String // Backend.EmitLCB.assemble lcb = .ok body})
    | .error e => accepted path (.error (LCB.assembleRefusal e))
  return ⟨route, loaded, target, some llvm, some ⟨lcb, body⟩⟩

/-- Build one program's two images in `stage` the way `concrete build` does. -/
def buildProgram (t : Target) (policy : NativePolicy.Policy) (program : String)
    (route : Interfaces.Route) (stage : FilePath) : CheckAnswer.Check Built := do
  let path := s!"tests/slice0/{program}.con"
  let selection ← selectionOf (policyTarget t).lcb route path
  let plans ← accepted path (Native.selectionPlans selection policy stage)
  IO.FS.createDirAll stage
  let builds ← accepted path (← (Native.runAccepted policy stage plans).run)
  let some lcbBuild := builds.find? (·.backend == "lcb") | fail s!"{path}: no LCB build"
  let some llvmBuild := builds.find? (·.backend == "llvm") | fail s!"{path}: no LLVM build"
  return ⟨selection, stage, [("lcb", ← IO.FS.readBinFile (stage / "lcb.exe")),
    ("llvm", ← IO.FS.readBinFile (stage / "llvm.exe"))], lcbBuild, llvmBuild⟩

/-- The pinned policy in environment variable `var` for census target `t`: decoded for `t`, its files verified. -/
def policyFrom (t : Target) (var : String) : IO NativePolicy.Policy := do
  let some path ← IO.getEnv var | fail s!"{var} is unset: run inside nix develop"
  let policy ← NativePolicy.loadFromStore (policyTarget t) path
  NativePolicy.verifyFiles policy
  return policy

/-- The census targets this host rebuilds, each with its policy, selected by
`CONCRETE_NATIVE_TARGET`. The aarch64-linux images are freestanding (owner decision 2026-12-10):
their policy (`CONCRETE_NATIVE_POLICY_AARCH64_LINUX`, from this host's pinned LLVM) needs no target
libc, so a host whose target is `x86_64-linux` or `aarch64-linux` rebuilds them, and the policy
must be the freestanding profile. The x86_64-linux images (static musl) are rebuilt only when the
target is `x86_64-linux`, with `CONCRETE_NATIVE_POLICY`. -/
def builtTargets : IO (List (Target × NativePolicy.Policy)) := do
  let some host ← IO.getEnv "CONCRETE_NATIVE_TARGET"
    | fail "CONCRETE_NATIVE_TARGET is unset: run inside nix develop"
  let x86 ← if host == Target.x86_64Linux.name then
      pure [(Target.x86_64Linux, ← policyFrom .x86_64Linux "CONCRETE_NATIVE_POLICY")]
    else pure []
  let arm ← if host == Target.x86_64Linux.name || host == Target.aarch64Linux.name then do
      let policy : NativePolicy.Policy ← policyFrom .aarch64Linux "CONCRETE_NATIVE_POLICY_AARCH64_LINUX"
      let .armLinuxFreestanding _ := policy.platform
        | fail "CONCRETE_NATIVE_POLICY_AARCH64_LINUX is not the freestanding aarch64-linux policy"
      pure [(Target.aarch64Linux, policy)]
    else pure []
  return x86 ++ arm

/-- The build with the linker's output replaced by `image`: a build of the same plan. The plan's trace check (`Native.check`)
accepts it as it accepts the original: what the linker wrote is the build's
(`P_build_orchestration`), so the producer must refuse a wrong image by its own checks of it. -/
def relinked (build : Native.AcceptedBuild) (image : ByteArray) :
    IO {relinked : Native.AcceptedBuild // relinked.planned = build.planned} := do
  let trace : Native.Trace := ⟨build.trace.records.map fun r =>
    if r.step.role == .handoff .linker then { r with outputs := [image] } else r⟩
  match accepted : Native.check build.plan trace with
  | .ok () => return ⟨{ build with trace, accepted }, rfl⟩
  | .error reason => fail s!"the plan refuses the relinked trace: {reason.render}"

/-- `image` with the little-endian 32-bit word at `offset`, which must be `old`, replaced by `new`. -/
def patchWord (image : ByteArray) (offset old new : Nat) : IO ByteArray := do
  let word (n : Nat) : ByteArray := ⟨#[n.toUInt8, (n >>> 8).toUInt8, (n >>> 16).toUInt8, (n >>> 24).toUInt8]⟩
  unless image.extract offset (offset + 4) == word old do
    fail s!"the answer image does not hold the expected word at {offset}"
  return image.extract 0 offset ++ word new ++ image.extract (offset + 4) image.size

/-- A manifest that sets the project's stack limit. -/
def stackManifest (limit : Nat) : ByteArray :=
  s!"language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = {limit}\n".toUTF8

/-- The records a build publishes for its image, as its names and texts: a note is its text, a
certificate or receipt only its name. -/
def recordsText (records : List (FilePath × ByteArray)) : String :=
  "; ".intercalate <| records.map fun (path, bytes) =>
    if path.toString.endsWith "-refused" then s!"{path}: {(String.fromUTF8! bytes).trimAsciiEnd}" else path.toString

/-- **The image-record controls on the real aarch64-linux builds** (header). -/
def receiptControls (policy : NativePolicy.Policy) (answer trap zero : Built) : IO Bool := do
  let env ← match ← Native.executableEnvironment.run with
    | .ok env => pure env
    | .error e => fail e.render
  let image (b : Built) := (b.images.lookup "lcb").getD .empty
  let recordsOf (b : Built) (build : Native.AcceptedBuild := b.lcb) :=
    Native.imageRecordsOf env policy b.stage b.selection build
  let published (b : Built) (records : List (FilePath × ByteArray)) : String :=
    match Native.Reproduce.checkImageRecords records env policy b.stage b.selection b.lcb with
    | .ok () => "accepted"
    | .error reason => reason
  let replace (records : List (FilePath × ByteArray)) (name : String) (change : ByteArray → ByteArray) :=
    records.map fun (path, bytes) => (path, if path.toString == name then change bytes else bytes)
  let flip (bytes : ByteArray) := bytes.set! (bytes.size / 2) (bytes.get! (bytes.size / 2) ^^^ 1)
  let mut ok := true
  let mut cases : List (String × String × String) := []
  if [answer, trap, zero].all fun b => b.lcb.trace.lcbBuild.image == image b then
    IO.println "ok   receipt: each accepted LCB trace records the image its build wrote"
  else
    IO.eprintln "FAIL receipt: an accepted LCB trace records another image than its build wrote"
    ok := false
  for (name, b) in [("answer", answer), ("trap", trap), ("zero", zero)] do
    let records := recordsOf b
    let certificate := b.stage / "lcb.cert"
    let inventory := b.stage / "lcb.link.sha256"
    IO.FS.writeBinFile certificate ((records.lookup (FilePath.mk "lcb.cert")).getD .empty)
    IO.FS.writeBinFile inventory b.lcb.inventory
    let verify (route : Interfaces.Route) : IO String := do
      match ← (Native.readImageFiles (fun _ => pure ()) b.selection.input.path (b.stage / "lcb.exe") certificate
        inventory none route).run with
      | .ok files => return match files.verify with
        | .ok () => "verified"
        | .error refusal => refusal.render
      | .error e => return e.render
    let otherRoute : Interfaces.Route := if b.selection.route = .checked then .unchecked else .checked
    cases := cases ++ [
      (s!"{name}.con's build ({if b.selection.route = .checked then "checked" else "unchecked"} route)", recordsText records, "lcb.cert; lcb.stack-fact; lcb.image-receipt"),
      (s!"{name}.con's published records", published b records, "accepted"),
      (s!"{name}.con's certificate with the build's inventory and route", ← verify b.selection.route, "verified"),
      (s!"{name}.con's certificate where the other route is claimed", ← verify otherRoute,
        NativeImage.CertificateFile.Refusal.render (.binding .route))]
  let stale := ((recordsOf zero).lookup (FilePath.mk "lcb.image-receipt")).getD .empty
  let differs (name : String) := s!"the published {name} is not the image record the verifier derives"
  let relinkedRecords (b : Built) (bytes : ByteArray) : IO String :=
    return recordsText (recordsOf b (← relinked b.lcb bytes).val)
  let noCertificate := "lcb.cert-refused: no certificate: " ++ NativeImage.CertificateFile.Refusal.observation.render ++
    "; lcb.stack-fact; lcb.image-receipt-refused: no image-validated receipt: the image has no certificate (lcb.cert-refused)" ++
    "; the claim of lcb.receipt stays conditional on its open premises"
  let returnWords := "lcb.cert; lcb.stack-fact; lcb.image-receipt-refused: no image-validated receipt: " ++
    NativeImage.Receipt.Refusal.returnWords.render ++ "; the claim of lcb.receipt stays conditional on its open premises"
  -- `ConcreteChecks.NativeImage.ImageReceipt.unnamed` and `ReturnCheckControls`' `reentry`,
  -- `reenterable` and `dataLoad`, on the bytes this build linked.
  let unnamed ← patchWord (image answer) 0x578 0x1fe 0x1ff
  let reentry ← patchWord (← patchWord (← patchWord (image answer) 0x2a4 0xb94003e9 0xb94013e9)
    0x2d8 0xb94003e9 0x528000e0) 0x2dc 0x5280200a 0x17ffffb3
  let reenterable ← patchWord (image answer) 0x2ec 0xd503201f 0x35fff5e9
  let dataLoad ← patchWord (← patchWord (image answer) 0x16c 0xb90003e9 0x100844ea) 0x170 0xb94003e9 0x39400149
  cases := cases ++ [
    ("answer.con's records with zero.con's receipt (stale)",
      published answer (replace (recordsOf answer) "lcb.image-receipt" fun _ => stale), differs "lcb.image-receipt"),
    ("answer.con's records with one byte of the receipt changed",
      published answer (replace (recordsOf answer) "lcb.image-receipt" flip), differs "lcb.image-receipt"),
    ("answer.con's records with one byte of the certificate changed",
      published answer (replace (recordsOf answer) "lcb.cert" flip), differs "lcb.cert"),
    ("answer.con's records with one byte of the stack fact changed",
      published answer (replace (recordsOf answer) "lcb.stack-fact" flip), differs "lcb.stack-fact"),
    ("zero.con's build linking the answer image", ← relinkedRecords zero (image answer), noCertificate),
    ("answer.con's build linking the trap LCB image", ← relinkedRecords answer (image trap), noCertificate),
    ("answer.con's build linking its image without a concrete_body symbol", ← relinkedRecords answer unnamed, returnWords),
    ("answer.con's build linking its image with a branch into the body", ← relinkedRecords answer reentry, returnWords),
    ("answer.con's build linking its image with a branch into the body that only the confinement check refuses",
      ← relinkedRecords answer reenterable, returnWords),
    ("answer.con's build linking its image with a load only the freshness check refuses",
      ← relinkedRecords answer dataLoad, returnWords)]
  for (label, verdict, expected) in cases do
    if verdict == expected then IO.println s!"ok   receipt: {label}: {verdict}"
    else
      IO.eprintln s!"FAIL receipt: {label}: {verdict}, expected {expected}"
      ok := false
  return ok

/-! ## The kernel's check of a published image -/

/-- The library `concrete verify` imports (`Library.root`), from the repository's build, its
`lean-compiler-backend` package and the toolchain, copied and imported as that command does
(`Library.snapshot`, `Library.importSnapshot`). -/
def importLibrary : IO Lean.Environment := do
  let lake : FilePath := ".lake"
  let path := [lake / "build" / "lib" / "lean",
    lake / "packages" / "lean-compiler-backend" / ".lake" / "build" / "lib" / "lean",
    (← Native.Library.sysroot) / "lib" / "lean"]
  let copy ← Native.Library.snapshot path
  try Native.Library.importSnapshot copy
  finally discard (IO.FS.removeDirAll copy.dir |>.toBaseIO)

/-- The published files of a build's LCB image as `concrete verify` reads them
(`VerifyCommand.readLCBImage`): its image, the certificate the build writes and the build's inventory. -/
def readOf (b : Built) : IO Native.Verify.LCBImageRead := do
  let (true, certificate) := Native.certificateRecord b.selection b.lcb
    | fail s!"{b.selection.input.path}: the build has no certificate"
  return {
    target := b.selection.target, route := b.selection.route
    sourcePath := .of b.selection.input.path.toUTF8.data.toList
    source := .of b.selection.input.source.data.toList
    manifest := b.selection.manifestBytes.map (.of ·.data.toList)
    inventory := .of b.lcb.inventory.data.toList
    certificate := .of certificate.data.toList
    image := .ofByteArray b.lcb.trace.lcbBuild.image }

/-- `p` with the image `image`, or its own, and the certificate `change` gives of the published one, under
the binding the writer gives that image for `p`'s source: the inventory lists the image, and every digest
the certificate file records is right. So nothing but the image and the certificate can be refused. -/
def rebound (p : Native.Verify.LCBImageRead) (image : ByteArray := NativeImage.Arm64Claim.bytesOf p.image)
    (change : NativeImage.Arm64Check.Certificate → NativeImage.Arm64Check.Certificate := id) :
    IO Native.Verify.LCBImageRead := do
  let published ← IO.ofExcept ((NativeImage.CertificateFile.parse p.certificate.bytes).mapError (·.render))
  let inventory := (NativePolicy.inventoryLine (sha256 image) "lcb.exe").toUTF8.data.toList
  let loaded ← IO.ofExcept (p.bytes.load.mapError Concrete.Refusal.render)
  let p := { p with image := .ofByteArray image, inventory := .of inventory }
  let binding ← IO.ofExcept ((NativeImage.CertificateFile.bindingOf p.image (p.claim loaded)).mapError (·.render))
  return { p with certificate := .of (NativeImage.CertificateFile.write ⟨binding, change published.certificate⟩) }

/-- `p`'s image with the LCB `write_all`, which its run does not reach, replaced by the LLVM image's
(`0xd8` bytes at file offset `0x1b4` of it, with the `write` stub; the bytes
`CertificateFileControls.bothBodies` adds), its inventory, which names it `llvm.exe`, and the certificate
the producer writes for it. -/
def llvmShown (p : Native.Verify.LCBImageRead) (llvm : ByteArray) : IO Native.Verify.LCBImageRead := do
  let own := NativeImage.Arm64Claim.bytesOf p.image
  let image := own.extract 0 0x1ac ++ llvm.extract 0x1b4 (0x1b4 + 0xd8) ++ own.extract (0x1ac + 0xd8) own.size
  let p := { p with
    image := .ofByteArray image
    inventory := .of (NativePolicy.inventoryLine (sha256 image) "llvm.exe").toUTF8.data.toList }
  let loaded ← IO.ofExcept (p.bytes.load.mapError Concrete.Refusal.render)
  let text ← IO.ofExcept ((NativeImage.CertificateFile.issue p.image (p.claim loaded)).mapError (·.render))
  return { p with certificate := .of text }

/-- The parts of `Native.Verify.lcbImage p`, in its order, and its value, as compiled code computes them. -/
def termParts (p : Native.Verify.LCBImageRead) : IO String := do
  let loaded ← IO.ofExcept (p.bytes.load.mapError Concrete.Refusal.render)
  let issued := match NativeImage.CertificateFile.issue p.image (p.claim loaded) with
    | .ok text => text == p.certificate.bytes
    | .error _ => false
  let lcb := NativeImage.ImageBackend.imageBackend p.image == some .lcb
  let checked ← match Driver.carriers (Driver.production (Native.Verify.lcbProfileOf p.target loaded)) p.route
      loaded.input.stageSource with
    | .error _ => fail "the registered run fails"
    | .ok c => pure (NativeImage.Receipt.imageChecks (Native.Verify.imageProfileOf p.target loaded [])
        loaded.input (c.output : Interfaces.LCBInput (Native.Verify.lcbProfileOf p.target loaded))
        (NativeImage.Arm64Claim.bytesOf p.image)).isOk
  return s!"certificate {issued}, LCB backend {lcb}, image checks {checked}: {Native.Verify.lcbImage p}"

/-- The peak resident memory of this process so far, in MB. -/
def peakMB : IO Nat := do
  for line in (← IO.FS.readFile "/proc/self/status").splitOn "\n" do
    if line.startsWith "VmHWM:" then
      return (String.ofList (line.toList.filter Char.isDigit)).toNat?.getD 0 / 1024
  return 0

/-- Have the kernel check the published image `p` with the hints `h`, as `concrete verify` does
(`VerifyCommand.kernelVerifyImage`), printing each piece's cost: the verdict, and for a refusal the piece
and the compiled reason. A piece the kernel did not decide has no verdict: it is an exception of `IO`, as it
is a tool failure of that command. -/
def kernelVerdict (env : Lean.Environment) (p : Native.Verify.LCBImageRead) (h : Native.Verify.LCBImageHints) :
    IO String := do
  let verdict ← Native.LcbImageCommand.check env p h fun piece cost => do
    IO.println s!"       {piece}: {cost.milliseconds} ms, {cost.heartbeats} heartbeats ({← peakMB} MB peak)"
    (← IO.getStdout).flush
  match verdict with
  | .checked cost =>
    IO.println s!"     kernel: checked in {cost.milliseconds} ms, {cost.heartbeats} heartbeats ({← peakMB} MB peak)"
    return "checked"
  | .refused piece => return s!"refused {piece.components.getLast!}: {Native.LcbImageCommand.reason p}"
  | .undecided reason => fail s!"kernel: {reason}"

/-- **The kernel-path controls on the real aarch64-linux builds** (header). -/
def kernelControls (env : Lean.Environment) (answer trap zero : Built) : IO Bool := do
  let own (p : Native.Verify.LCBImageRead) := kernelVerdict env p (Native.LcbImageCommand.hintsOf p)
  let built ← readOf answer
  let image := answer.lcb.trace.lcbBuild.image
  let certificate (reason : NativeImage.CertificateFile.Refusal) :=
    NativeImage.Receipt.Refusal.render (.certificate reason)
  -- The offsets of `ConcreteChecks.NativeImage.CheckWitnesses.lcbSvcImage` and `lcbUdfAltered`, and of
  -- `ImageReceipt.unnamed`.
  let svc ← patchWord image 0x15c 0x14000001 0xd4000001
  let runtime ← patchWord image 0x334 0 1
  let unnamed ← patchWord image 0x578 0x1fe 0x1ff
  let other := { built with
    source := .of zero.selection.input.source.data.toList
    sourcePath := .of zero.selection.input.path.toUTF8.data.toList }
  let altered ← rebound built runtime
  let limited (limit : Nat) := rebound { built with manifest := some (.of (stackManifest limit).data.toList) }
  let some llvm := answer.images.lookup "llvm" | fail "answer.con: no LLVM image"
  let llvmShown ← llvmShown built llvm
  let cases : List (String × IO String × String) := [
    ("answer.con's published image (checked route)", own built, "checked"),
    ("trap.con's published image (unchecked route)", do own (← readOf trap), "checked"),
    ("the parts of the term for answer.con's published image", termParts built,
      "certificate true, LCB backend true, image checks true: true"),
    -- The backend alone refuses an image with LLVM's `write_all` that the producer certified.
    ("the parts of the term for the image with LLVM's write_all, certified as llvm.exe", termParts llvmShown,
      "certificate true, LCB backend false, image checks true: false"),
    ("the image with LLVM's write_all, certified as llvm.exe", own llvmShown,
      "refused imageShown: " ++ Native.LcbImageCommand.notLcb),
    ("a planted system call, certified for the altered image", do own (← rebound built svc),
      "refused imageDerived: " ++ certificate .uncertified),
    ("altered runtime bytes, certified for the altered image", own altered,
      "refused imageChecked: " ++ certificate .check),
    ("zero.con as the source, certified for it", do own (← rebound other),
      "refused imageClaimed: " ++ certificate .observation),
    ("a certificate with a larger bound", do own (← rebound built (change := fun c => { c with bound := c.bound + 1 })),
      "refused imageDerived: " ++ NativeImage.Receipt.Refusal.undetermined.render),
    ("a certificate with a larger window", do own (← rebound built (change := fun c => { c with window := c.window + 16 })),
      "refused imageDerived: " ++ NativeImage.Receipt.Refusal.undetermined.render),
    ("the image without a concrete_body symbol", do own (← rebound built unnamed),
      "refused imageSite: " ++ NativeImage.Receipt.Refusal.returnWords.render),
    ("the project's stack limit 64, the image's demand", do own (← limited 64), "checked"),
    ("the project's stack limit 63, one byte below the demand", do own (← limited 63),
      "refused imageClaimed: " ++ NativeImage.Receipt.Refusal.replay.render),
    -- The compiled path accepted `answer`'s build: every value it computed for it, handed to the kernel
    -- with the altered image in the place of that build's.
    ("the altered image with every value compiled code computed for the accepted build",
      kernelVerdict env { built with image := .ofByteArray runtime } (Native.LcbImageCommand.hintsOf built),
      "refused imageChecked: " ++ certificate .inventory)]
  let mut ok := true
  for (label, run, expected) in cases do
    let verdict ← run
    if verdict == expected then IO.println s!"ok   kernel: {label}: {verdict}"
    else
      IO.eprintln s!"FAIL kernel: {label}: {verdict}, expected {expected}"
      ok := false
  return ok

/-- The kernel-path controls on fresh builds, or with `program` only the kernel's check of that program's
published image on that route, for its cost. They need the aarch64-linux policy, as the fresh build of
those images does. -/
def kernelMode (program : Option (String × Interfaces.Route)) : CheckAnswer.Check Bool := do
  let some (t, policy) := (← builtTargets).find? (·.1 == .aarch64Linux)
    | IO.println "skip kernel: this host builds no aarch64-linux image"
      return true
  let env ← importLibrary
  IO.println s!"     kernel: library imported ({← peakMB} MB peak)"
  let work ← IO.FS.createTempDir
  let build (name : String) (route : Interfaces.Route) := buildProgram t policy name route (work / name)
  try
    match program with
    | some (name, route) =>
      let p ← readOf (← build name route)
      let verdict ← kernelVerdict env p (Native.LcbImageCommand.hintsOf p)
      IO.println s!"     kernel: {name}.con's published image, {p.image.length} bytes: {verdict}"
      return verdict == "checked"
    | none =>
      kernelControls env (← build "answer" .checked) (← build "trap" .unchecked) (← build "zero" .checked)
  finally IO.FS.removeDirAll work

/-- A selection's builds with each linked image damaged in its ELF magic: still builds of the selection's
plans, so what publication takes (`Native.PlannedBuilds`). No program `concrete build` accepts is known to
link an image the checker refuses. -/
def damaged {selection : Driver.Selection} {policy : NativePolicy.Policy} {stage : FilePath}
    (built : Native.PlannedBuilds selection policy stage) : IO (Native.PlannedBuilds selection policy stage) := do
  let rec go : (builds : List Native.AcceptedBuild) →
      IO {relinked : List Native.AcceptedBuild // relinked.map (·.planned) = builds.map (·.planned)}
    | [] => return ⟨[], rfl⟩
    | build :: rest => do
      let some (_, image) := build.image? | fail s!"the {build.backend} build has no image"
      let ⟨first, same⟩ ← relinked build (image.set! 0 0)
      let ⟨others, sameRest⟩ ← go rest
      return ⟨first :: others, by simp [same, sameRest]⟩
  let ⟨builds, same⟩ ← go built.val
  return ⟨builds, same ▸ built.property⟩

/-- **The stack policy on the real aarch64-linux builds** (header), in the directory `work`. -/
def stackControls (policy : NativePolicy.Policy) (answer trap : Built) (work : FilePath) : CheckAnswer.Check Bool := do
  let env ← match ← Native.executableEnvironment.run with
    | .ok env => pure env
    | .error e => fail e.render
  let refusal (r : Concrete.Refusal) := s!"{r.code}, exit {r.exitCode}: {r.message}"
  -- `concrete build`'s publication of one backend, with the images it linked damaged or not: what it
  -- gives, and what it leaves. A failure of a tool is no verdict, so it is an exception of `IO`.
  let publish (selection : Driver.Selection) (damage : Bool) : IO String := do
    let ops := Native.publicationIO policy selection env
    let ops := if damage then
        { ops with prepare := fun stage => Native.publicationResult <| (do
            let built ← Native.buildSelection policy stage selection
            ExceptT.mk (pure (Native.prepareBuilds policy selection env stage (← damaged built)))).run }
      else ops
    IO.FS.createDirAll work
    let verdict ← match ← (Native.buildIntoWith ops (work / "out")).run with
      | .ok () => pure "published"
      | .error r =>
        if toolFailure r then fail s!"{selection.input.path}: {r.render}" else pure (refusal r)
    let left := (← work.readDir).toList.map (·.fileName)
    IO.FS.removeDirAll work
    return s!"{verdict}; left: {", ".intercalate left}"
  let largest := 9223372036854775807
  let mut ok := true
  for (b, bounds) in [(answer, [("LCB", 64), ("LLVM", 32)]), (trap, [("LCB", 400), ("LLVM", 96)])] do
    for (backend, bound) in bounds do
      let path := b.selection.input.path
      let at_ (limit : Nat) : CheckAnswer.Check Driver.Selection := do
        let both ← selectionOf b.selection.target b.selection.route path (some (stackManifest limit))
        return if backend == "LCB" then { both with llvm := none } else { both with lcb := none }
      let refused (reason : String) := s!"POLICY, exit 1: {backend} backend: static stack bound {reason}"
      let exceeds := s!"{bound} bytes exceeds `policy.max-stack-bytes` = {bound - 1} bytes"
      let mut cases := [
        (s!"the limit {bound}, equal to the bound", ← publish (← at_ bound) false, "published; left: out"),
        (s!"the limit {bound - 1}, one byte below it", ← publish (← at_ (bound - 1)) false, refused exceeds ++ "; left: "),
        ("the largest limit", ← publish (← at_ largest) false, "published; left: out"),
        ("the largest limit, on an image the checker refuses", ← publish (← at_ largest) true,
          refused ("not established (the final-image checker does not accept the linked image) " ++
            "against `policy.max-stack-bytes` = 9,223,372,036,854,775,807 bytes") ++ "; left: ")]
      -- The records the same build has at each limit, and `concrete verify`'s check of exactly those.
      let build := if backend == "LCB" then b.lcb else b.llvm
      let records (limit : Nat) : CheckAnswer.Check (List (FilePath × ByteArray)) := return Native.imageRecordsOf env policy b.stage (← at_ limit) build
      let verified (limit : Nat) : CheckAnswer.Check String := do
        return match Native.Reproduce.checkImageRecords (← records limit) env policy b.stage (← at_ limit) build with
          | .ok () => "accepted"
          | .error reason => reason
      cases := cases ++ [
        (s!"the image's records at the limit {bound}", ← verified bound, "accepted"),
        (s!"the image's records at the limit {bound - 1}", ← verified (bound - 1),
          s!"the image breaks the project's stack policy: {backend} backend: static stack bound {exceeds}")]
      if backend == "LCB" then
        cases := cases ++ [
          (s!"the image claim at the limit {bound}", recordsText (← records bound), "lcb.cert; lcb.stack-fact; lcb.image-receipt"),
          (s!"the image claim at the limit {bound - 1}", recordsText (← records (bound - 1)),
            "lcb.cert; lcb.stack-fact; lcb.image-receipt-refused: no image-validated receipt: " ++
              NativeImage.Receipt.Refusal.replay.render ++ "; the claim of lcb.receipt stays conditional on its open premises")]
      for (label, actual, expected) in cases do
        if actual == expected then IO.println s!"ok   stack policy: {path} [{backend}], {label}: {actual}"
        else
          IO.eprintln s!"FAIL stack policy: {path} [{backend}], {label}: {actual}, expected {expected}"
          ok := false
  return ok

/-- Rebuild the images of every target this host builds and compare them with (or, under
`--update`, write them over) the committed ones. -/
def freshBuild (update : Bool) : CheckAnswer.Check Bool := do
  let built ← builtTargets
  if built.isEmpty then
    IO.println s!"skip fresh build: this host builds neither census target; the nix-package job of each target builds and compares its images"
    return true
  let mut ok := true
  for (t, policy) in built do
    let work ← IO.FS.createTempDir
    let (images, receiptsOk) ← try
        let answer ← buildProgram t policy "answer" .checked (work / "answer")
        let trap ← buildProgram t policy "trap" .unchecked (work / "trap")
        let receiptsOk ← if t == .aarch64Linux then
            let receipts ← receiptControls policy answer trap (← buildProgram t policy "zero" .checked (work / "zero"))
            pure ((← stackControls policy answer trap (work / "stack")) && receipts)
          else pure true
        pure (answer.images.map (fun (b, x) => (imageName "answer" b, x)) ++
          trap.images.map (fun (b, x) => (imageName "trap" b, x)), receiptsOk)
      finally IO.FS.removeDirAll work
    ok := receiptsOk && ok
    for (name, fresh) in images do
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

/-- The A64 instructions an objdump mnemonic can name: an alias names the instructions it is an
alias of (Arm ARM, each alias's "is preferred when" condition), any other mnemonic itself. -/
def a64Bases (m : String) : List String :=
  match m with
  | "mov" => ["orr", "add", "movz", "movn", "umov", "ins", "dup"]
  | "mvn" => ["orn"] | "tst" => ["ands"] | "cmp" => ["subs"] | "cmn" => ["adds"]
  | "neg" => ["sub"] | "negs" => ["subs"] | "ngc" => ["sbc"] | "ngcs" => ["sbcs"]
  | "lsl" => ["ubfm", "lslv"] | "lsr" => ["ubfm", "lsrv"] | "asr" => ["sbfm", "asrv"]
  | "ror" => ["extr", "rorv"]
  | "ubfx" | "ubfiz" | "uxtb" | "uxth" => ["ubfm"]
  | "sbfx" | "sbfiz" | "sxtb" | "sxth" | "sxtw" => ["sbfm"]
  | "bfi" | "bfxil" | "bfc" => ["bfm"]
  | "cset" | "cinc" => ["csinc"] | "csetm" | "cinv" => ["csinv"] | "cneg" => ["csneg"]
  | "mul" => ["madd"] | "mneg" => ["msub"] | "smull" => ["smaddl"] | "umull" => ["umaddl"]
  | "smnegl" => ["smsubl"] | "umnegl" => ["umsubl"]
  | "nop" | "yield" | "wfe" | "wfi" | "sev" | "sevl" | "dgh" | "csdb" | "bti" | "paciasp"
  | "autiasp" => ["hint"]
  | "dc" | "ic" | "at" | "tlbi" => ["sys"]
  | "stadd" => ["ldadd"] | "staddl" => ["ldaddl"] | "stclr" => ["ldclr"] | "stset" => ["ldset"]
  | "steor" => ["ldeor"]
  | _ => [m]

/-- The executable sections objdump disassembles, as `(address, size)`, from `llvm-objdump -h`
rows `<idx> <name> <size> <vma> TEXT`. -/
def parseTextSections (text : String) : List (Nat × Nat) :=
  (text.splitOn "\n").filterMap fun line =>
    match (line.splitOn " ").filter (!·.isEmpty) with
    | [_, _, size, vma, "TEXT"] => do pure (← parseHex vma, ← parseHex size)
    | _ => none

/-- Cross-check one image's census with objdump's disassembly. Inside the executable sections
objdump disassembles, the census's instruction addresses and objdump's are the same; at each,
the census's length equals objdump's parsed length (on x86-64 the number of bytes objdump prints;
on aarch64 the parser assigns 4 to every row, so there it checks only that the census's length is
4), the two agree on whether the word is
known, and on aarch64 on whether it is `udf`; the census decodes the file bytes of executable segments outside those sections too
(padding, and headers a segment maps), which objdump does not print, and none of them may be
reachable. Returns the form → mnemonics observed, for the per-target functional check, or an error
message. -/
def crossCheck (t : Target) (path : FilePath) (c : ImageCensus) :
    IO (Except String (List (String × String))) := do
  let some llvm ← IO.getEnv "CONCRETE_SLICE0_LLVM"
    | fail "CONCRETE_SLICE0_LLVM is unset: run inside nix develop"
  let out ← IO.Process.output { cmd := s!"{llvm}/llvm-objdump", args := #["-d", "-z", path.toString] }
  if out.exitCode != 0 then return .error s!"llvm-objdump failed on {path}: {out.stderr}"
  let lines := parseObjdump t out.stdout
  if lines.isEmpty then return .error s!"llvm-objdump printed no instructions for {path}"
  let headers ← IO.Process.output { cmd := s!"{llvm}/llvm-objdump", args := #["-h", path.toString] }
  if headers.exitCode != 0 then return .error s!"llvm-objdump -h failed on {path}: {headers.stderr}"
  let sections := parseTextSections headers.stdout
  if sections.isEmpty then return .error s!"llvm-objdump -h lists no executable section in {path}"
  let inSection (a : Nat) : Bool := sections.any fun (v, n) => v ≤ a && a < v + n
  let objAddrs : Std.HashMap Nat Unit := lines.foldl (fun m l => m.insert l.address ()) {}
  for i in c.insns do
    if inSection i.address then
      unless objAddrs.contains i.address do
        return .error s!"{path}: the census has an instruction at {hex i.address} ({i.form}) inside an executable section where objdump has no boundary"
    else if c.reach.reachable.contains i.address then
      return .error s!"{path}: the reachable instruction at {hex i.address} ({i.form}) is outside every executable section, so objdump does not check it"
  let byAddr : Std.HashMap Nat Insn := c.insns.foldl (fun m i => m.insert i.address i) {}
  let mut pairs : Array (String × String) := #[]
  for l in lines do
    let some i := byAddr[l.address]?
      | return .error s!"{path}: objdump has an instruction at {hex l.address} ({l.mnemonic}) where the census has no boundary"
    if i.length != l.length then
      return .error s!"{path}: at {hex l.address} objdump's parsed length is {l.length} ({l.mnemonic}), the census's {i.length} ({i.form})"
    if i.known == isUnknownMnemonic l.mnemonic then
      return .error s!"{path}: at {hex l.address} objdump says {l.mnemonic}, the census {i.form} (known={i.known})"
    if (l.mnemonic == "udf") != (i.form == "udf") && t == .aarch64Linux then
      return .error s!"{path}: at {hex l.address} objdump says {l.mnemonic}, the census {i.form}"
    if i.known then pairs := pairs.push (i.form, l.mnemonic)
  return .ok pairs.toList

/-- The forms whose objdump mnemonics name two instructions (see the module comment): on x86-64 a
form printed with two mnemonics; on AArch64 a form whose mnemonics name no common instruction
(`a64Bases`). Instructions that print with one mnemonic, such as `fcmp` with a register and with
`#0.0`, are not told apart. -/
def formsFunctional (t : Target) (pairs : List (String × String)) : List String := Id.run do
  let mut byForm : Std.HashMap String (List String) := {}
  for (f, m) in pairs do
    let ms := byForm.getD f []
    unless ms.contains m do byForm := byForm.insert f (m :: ms)
  let mut bad : Array String := #[]
  for (f, ms) in byForm.toList do
    let one : Bool := match t, ms with
      | .x86_64Linux, _ => ms.length ≤ 1
      | .aarch64Linux, [] => true
      | .aarch64Linux, m :: rest => (a64Bases m).any fun b => rest.all fun m' => (a64Bases m').contains b
    unless one do bad := bad.push s!"{f}: {", ".intercalate ms}"
  return bad.toList

/-! ## Rendering -/

/-- The hexadecimal literal of the little-endian number of `b`. -/
def leHex (b : List UInt8) : String :=
  let digits := (String.join (b.reverse.map fun x => X86_64.hex2 x.toNat)).dropWhile (· == '0')
  "0x" ++ if digits.isEmpty then "0" else digits.toString

/-- An image as an `LEBytes` term: its 48-byte little-endian chunks, lowest first, one per line
(`LEBytes.ofChunks`). A single sum of chunk terms takes the elaborator minutes for a whole image. -/
def leLiteral (b : ByteArray) : String :=
  let bytes := b.toList
  let chunks := (List.range ((bytes.length + 47) / 48)).map fun i => leHex ((bytes.drop (48 * i)).take 48)
  s!"LEBytes.ofChunks [{",\n    ".intercalate chunks}] {b.size}"

def renderNumber : Option Nat → String
  | some n => toString n
  | none => "unknown"

/-- An image's census text; fails on a reachable unknown instruction, a stray address or an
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
    fail s!"{name}: followed addresses that are not swept instruction addresses: {", ".intercalate (r.stray.map hex)}"
  unless r.incomplete.isEmpty do
    fail s!"{name}: the reachability closure ran out of its bound"
  out := out ++ s!"  reach roots={r.roots} indirect={r.indirect.length} syscalls={r.syscalls.length}\n"
  for i in r.indirect do
    out := out ++ s!"  indirect {hex i.address} {i.form}\n"
  for (a, n) in r.syscalls do
    out := out ++ s!"  syscall {hex a} nr={renderNumber n}\n"
  return out

/-! ## Vendored decoder coverage (aarch64-linux) -/

/-- The little-endian 32-bit word of `bytes` at a census instruction of segment `seg`. -/
def wordAt (bytes : ByteArray) (seg : Segment) (i : Insn) : Nat :=
  let o := seg.fileOffset + (i.address - seg.address)
  (List.range 4).foldl (fun acc k => acc + (bytes.get! (o + k)).toNat * 256 ^ k) 0

/-- What the vendored DeepMind decoder (`Arm64.decode`) makes of a word, recorded whatever the machine
does with it: `svc #0`, an instruction inside the checked Linux domain (`Arm64Svc.inDomain`), one
outside it, or nothing (refused). -/
inductive Decoded where
  | svc | inDomain | outside | refused
  deriving DecidableEq

def decoded (w : BitVec 32) : Decoded :=
  match Arm64.decode w with
  | none => .refused
  | some i => if i = Arm64Svc.svc0 then .svc else if Arm64Svc.inDomain i then .inDomain else .outside

/-- How the checker's machine (`Arm64Svc.Step`) treats a word: the decoder's result, and separately
whether the word is a UDF word (`Arm64Svc.udfWord`), where the machine's step is `SIGILL` whatever
the decoder makes of it. -/
structure MachineWord where
  decoder : Decoded
  udf : Bool
  deriving DecidableEq

def machineWord (w : BitVec 32) : MachineWord := ⟨decoded w, Arm64Svc.udfWord w⟩

/-- The word's class admits a machine step rule: a UDF word (`Step.undefined`), or a word decoded as
`svc #0` or as an instruction in the domain. A classification of the word only: it checks no state,
fetch or `SvcStep` successor. -/
def MachineWord.steps (m : MachineWord) : Bool :=
  m.udf || m.decoder == .svc || m.decoder == .inDomain

/-- Per instruction of an aarch64 image: its form, whether the census reaches it, and how the
machine of the checker treats its word (`machineWord`). -/
def vendoredDecodes (bytes : ByteArray) (c : ImageCensus) : List (String × Bool × MachineWord) :=
  c.code.flatMap fun code => code.insns.map fun i =>
    (i.form, c.reach.reachable.contains i.address, machineWord (BitVec.ofNat 32 (wordAt bytes code.segment i)))

/-- The coverage rows (`vendored` form, then swept words the vendored decoder decodes and refuses,
then reachable words it decodes, refuses, and decodes to an instruction outside the domain, then
reachable UDF words, over the target's images) and the violations: a reachable word of a form other
than `udf` whose class `MachineWord.steps` rejects, a `udf` word that is not a UDF word, or a UDF
word of another form (the last two on every row, reached or not). The decoder's acceptance is counted as it is: it accepts
`udf #imm` for `imm ≠ 0` and refuses `udf #0`, and either way the machine's step there is `SIGILL`.
`udf #0` is the entry object's permanently undefined word (`Concrete.NativeEntry.udf0`). -/
def vendoredCoverage (rows : List (String × Bool × MachineWord)) : String × List String := Id.run do
  let forms := (rows.map (·.1)).foldl (fun acc k => bump k acc) []
  let accepted (m : MachineWord) := m.decoder != .refused
  let mut text := s!"vendored-decoder words={rows.length} refused={(rows.filter (!accepted ·.2.2)).length} " ++
    s!"udf-words={(rows.filter (·.2.2.udf)).length} " ++
    s!"outside-domain={(rows.filter (·.2.2.decoder == .outside)).length}\n"
  let mut errors := []
  for (form, _) in forms do
    let mine := rows.filter (·.1 == form)
    let n (p : Bool × MachineWord → Bool) := (mine.filter fun r => p r.2).length
    text := text ++ s!"vendored\t{n (accepted ·.2)}\t{n (!accepted ·.2)}\t{n fun r => r.1 && accepted r.2}\t" ++
      s!"{n fun r => r.1 && !accepted r.2}\t{n fun r => r.1 && r.2.decoder == .outside}\t" ++
      s!"{n fun r => r.1 && r.2.udf}\t{form}\n"
    if form == "udf" then
      if n (!·.2.udf) != 0 then errors := errors ++ [s!"a udf word is not in the UDF space"]
    else
      if n (·.2.udf) != 0 then errors := errors ++ [s!"a {form} word is in the UDF space"]
      if n (fun r => r.1 && !r.2.steps) != 0 then
        errors := errors ++ [s!"a reachable {form} word is in no machine step rule's word class (MachineWord.steps)"]
  return (text, errors)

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
  let mut vendored : List (String × Bool × MachineWord) := []
  for (program, backend) in images do
    let name := imageName program backend
    let path := imageRoot / t.name / (name ++ ".exe")
    let bytes ← IO.FS.readBinFile path
    let c ← match census t bytes with
      | .ok c => pure c
      | .error e => fail s!"{path}: the ELF reader refuses the image: {repr e}"
    text := text ++ (← renderImage name bytes c)
    if t == .aarch64Linux then vendored := vendored ++ vendoredDecodes bytes c
    columns := columns ++ [(tally c.forms, tally (c.reachableInsns.map (·.form)))]
    match ← crossCheck t path c with
    | .ok ps => pairs := pairs ++ ps
    | .error e => errors := errors ++ [e]
    let id := leanName t name
    fixtures := fixtures ++ s!"\n/-- `{path}`, sha256 `{sha256 bytes}`, in 48-byte little-endian chunks. -/\n" ++
      s!"def {id} : LEBytes := {leLiteral bytes}\n"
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
  if t == .aarch64Linux then
    let (rows, violations) := vendoredCoverage vendored
    text := text ++ "# `vendored` rows: per form, over the four images, swept words the vendored DeepMind decoder\n" ++
      "# (Arm64.decode) decodes and refuses, then reachable words it decodes, refuses, and decodes to an\n" ++
      "# instruction outside the checked Linux domain (Arm64Svc.inDomain), then reachable UDF words\n" ++
      "# (Arm64Svc.udfWord), where the machine's step is SIGILL whatever the decoder makes of the word.\n" ++
      "# Every reachable word but a `udf` must decode inside the domain or be `svc #0`; every `udf`\n" ++
      "# word, and no other, is a UDF word.\n" ++ rows
    errors := errors ++ violations.map (s!"{t.name}: " ++ ·)
  return (text, fixtures, errors)

def fixtureModule (defs : String) : String :=
  "import Concrete.NativeImage.Elf64\n\n/-!\n# The committed slice-0 fixture images (generated)\n\n" ++
  "Generated by `scripts/checks/compiler/native_image_census.lean --update` from the images under\n" ++
  "`tests/golden/native_image/`; the same script, without `--update`, checks that this file is what\n" ++
  "those images give. Each definition is a whole image as `LEBytes` (`LEBytes.ofChunks`): one\n" ++
  "little-endian number and the image's length, so a kernel reads byte `i` with one big-number\n" ++
  "division and remainder instead of walking an array's list (`LEBytes.get_ofByteArray`).\n-/\n\nopen Concrete.NativeImage.Elf64\n\n" ++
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

def x86Number (b : List Nat) : Option NumberEffect :=
  (X86_64.decode (fun i => b[i]?) 0).map (·.number)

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
  ("the decoder decodes mov %eax, %edi and reports clobbers, not keeps (reg names rax)",
    ((X86_64.decode (fun i => [0x89, 0xc7][i]?) 0).map (·.number)) == some .clobbers),
  ("mov w8, #0x5d sets the number", (AArch64.decode 0x52800ba8 0 []).number == .sets 0x5d),
  ("xor %eax, %eax sets the number; xor %ax, %ax keeps rax's upper bits, so it does not",
    x86Number [0x31, 0xc0] == some (.sets 0) && x86Number [0x66, 0x31, 0xc0] == some .clobbers),
  ("rdtscp (0f 01 f9) writes eax; invlpg (0f 01 /7, memory form) does not",
    x86Number [0x0f, 0x01, 0xf9] == some .clobbers && x86Number [0x0f, 0x01, 0x39] == some .keeps),
  ("getsec (0f 37) writes eax", x86Number [0x0f, 0x37] == some .clobbers),
  ("mov $5, %ah changes the number, mov $5, %spl (REX) does not",
    x86Number [0xb4, 5] == some .clobbers && x86Number [0x40, 0xb4, 5] == some .keeps),
  ("mov %cl, %ah and mov %ah, %cl name rax; with a REX prefix (spl) they do not",
    x86Number [0x88, 0xcc] == some .clobbers && x86Number [0x88, 0xe1] == some .clobbers &&
    x86Number [0x40, 0x88, 0xcc] == some .keeps && x86Number [0x40, 0x88, 0xe1] == some .keeps),
  ("REX.X makes SIB index 4 name r12", x86Forms [0x42, 0x8b, 0x04, 0x20] != x86Forms [0x40, 0x8b, 0x04, 0x20]),
  ("a displacement past the end of the bytes is no instruction",
    x86Length [0x89, 0x45] == none && x86Length [0x89, 0x45, 0] == some 3),
  ("an unallocated 32-bit A64 move-wide (hw = 2) is unknown; the 64-bit one is not",
    AArch64.classify 0x52c00028 == none && AArch64.classify 0xd2c00028 != none),
  ("A64 aliases of one instruction share a form; of two instructions they do not",
    formsFunctional .aarch64Linux [("f", "lsl"), ("f", "lsr"), ("f", "ubfx")] == [] &&
    formsFunctional .aarch64Linux [("f", "lsl"), ("f", "asr")] != []),
  ("a reachable brk #1 (which the vendored evaluator alone exits 101 on) is reported as in no step rule's word class; unreached, it passes",
    (machineWord 0xd4200020#32).decoder == .outside &&
    (vendoredCoverage [("brk", true, machineWord 0xd4200020#32)]).2 != [] &&
    (vendoredCoverage [("brk", false, machineWord 0xd4200020#32)]).2 == []),
  ("reachable DC ZVA, MRS DCZID_EL0, WFI and DMB are reported as in no step rule's word class; NOP is in one",
    [0xd50b7420#32, 0xd53b00e0#32, 0xd503207f#32, 0xd5033bbf#32].all (fun w =>
      (machineWord w).decoder == .outside && (vendoredCoverage [("sys", true, machineWord w)]).2 != []) &&
    (vendoredCoverage [("nop", true, machineWord 0xd503201f#32)]).2 == []),
  ("udf #0 is a UDF word the decoder refuses, udf #1 one it accepts; both pass as udf, and a udf form word outside the UDF space, and a UDF word of another form, are reported",
    machineWord 0#32 == ⟨.refused, true⟩ && machineWord 1#32 == ⟨.outside, true⟩ &&
    (vendoredCoverage [("udf", true, machineWord 0#32), ("udf", true, machineWord 1#32)]).2 == [] &&
    (vendoredCoverage [("udf", false, machineWord 0xd4000001#32)]).2 != [] &&
    (vendoredCoverage [("nop", false, machineWord 0#32)]).2 != [])]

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
  -- The objdump cross-check: one planted census instruction, at a non-boundary inside `.text` or
  -- outside every executable section (the first segment's address, where the ELF header is).
  let plant (a : Nat) (reachable : Bool) : ImageCensus :=
    let i : Insn :=
      { address := a, length := 1, form := "control", known := true, flow := Flow.next
        constants := [], number := NumberEffect.keeps }
    let reach := if reachable then c.reach.reachable.insert a () else c.reach.reachable
    { c with code := c.code ++ [⟨code.segment, [i]⟩], reach := { c.reach with reachable := reach } }
  let refusedFor (r : Except String (List (String × String))) (reason : String) : Bool :=
    match r with | .error e => 1 < (e.splitOn reason).length | .ok _ => false
  let inner := (c.insns.find? fun i => c.headers.entry ≤ i.address && 2 ≤ i.length).map (·.address + 1)
  let header := (c.headers.segments.head?.map (·.address)).getD 0
  let baseline := (← crossCheck t path c) matches .ok _
  let midSection ← match inner with
    | some a => pure (refusedFor (← crossCheck t path (plant a false)) "where objdump has no boundary")
    | none => pure false
  let outsideUnreached := (← crossCheck t path (plant header false)) matches .ok _
  let outsideReached := refusedFor (← crossCheck t path (plant header true)) "outside every executable section"
  let crossOk := baseline && midSection && outsideUnreached && outsideReached
  if flippedOk && refused && plantedOk && crossOk then
    IO.println s!"ok   {t.name} controls: a flipped code byte changes the census; a broken magic number is refused; an unknown encoding at the entry is reported; the objdump cross-check refuses a census boundary inside .text that objdump lacks and a reachable instruction outside the executable sections, not an unreached one"
    return true
  IO.eprintln s!"FAIL {t.name} controls: flipped byte changed the census: {flippedOk}; broken magic refused: {refused}; planted unknown reported: {plantedOk}; cross-check (baseline, mid-section, outside unreached, outside reached): {baseline} {midSection} {outsideUnreached} {outsideReached}"
  return false

def main (args : List String) : IO UInt32 := do
  let kernel (program : Option (String × Interfaces.Route)) : IO UInt32 := do
    match ← (kernelMode program).run with
    | .ok passed => Concrete.CheckAnswer.report (if passed then 0 else 1)
    | .error why =>
      IO.eprintln s!"FAIL kernel: {why}"
      Concrete.CheckAnswer.report 1
  match args with
  | ["--kernel"] => return ← kernel none
  | ["--kernel", program, "checked"] => return ← kernel (some (program, .checked))
  | ["--kernel", program, "unchecked"] => return ← kernel (some (program, .unchecked))
  | _ => pure ()
  let update ← match args with
    | [] => pure false
    | ["--update"] => pure true
    | _ => fail "usage: native_image_census.lean [--update | --kernel [PROGRAM checked|unchecked]]"
  let mut ok := true
  for (label, passed) in decoderControls do
    if passed then IO.println s!"ok   decoder control: {label}"
    else
      IO.eprintln s!"FAIL decoder control: {label}"
      ok := false
  for t in targets do
    ok := (← imageControls t) && ok
  match ← (freshBuild update).run with
  | .ok passed => ok := passed && ok
  | .error why =>
    IO.eprintln s!"FAIL fresh build: {why}"
    ok := false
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
  -- The verdict, reported on the answer channel (`Concrete.CheckAnswer`); an `IO` exception above
  -- escapes unreported, which the gates read as a tool failure.
  Concrete.CheckAnswer.report (if ok then 0 else 1)
