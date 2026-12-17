import Concrete.Native.KernelCheck
import Concrete.Native.VerifyLcbImage

/-!
# Having the kernel check a published LCB image (R-0754)

`concrete verify` has the Lean kernel check `Verify.lcbImage p = true` (`Concrete.Native.VerifyLcbImage`)
for the `lcb.exe`, `lcb.cert` and `lcb.link.sha256` of a publication that holds `lcb.image-receipt`, and the
development CLI's `concrete verify-image` for an LCB image and the certificate and inventory it is given.
`check` has the kernel add one declaration for each piece (`Verify.Pieces`), in the structure's order,
each within `kernelBudget`, and then the theorem `Verify.lcbImage p = true`, whose proof is
`Verify.lcbImage_of` of those declarations. The theorem's statement holds only the read. Compiled code
supplies the read's literals and the hints (`hintsOf`), so it can make the kernel refuse a valid image
and cannot make it accept an invalid one: the verdict is the kernel's.

The hinted certificate and digests are the ones the published `lcb.cert` holds, not ones recomputed
from the image, so an image whose certificate is wrong is refused by the kernel at the piece that
compares them. A file that does not read as a certificate, and an image without a call site, word or
table, get hints that fail (`hintsOf`). After a refusal, compiled code names a check the image fails
(`reason`), in the order of the term (`Verify.lcbImage`); the name explains the refusal and decides
nothing.

**Cost**, measured on `x86_64-linux` (2026-12-16 and 17) on the images of real cross builds, one process each
(`native_image_census.lean --kernel PROGRAM ROUTE`); the peak is the process's, of which the imported
library is 1.9 GB (a GB here is 1000 MiB):

| program, route | image | certificate | kernel time | heartbeats | peak |
|---|---|---|---|---|---|
| `answer`, checked | 2600 B | 2300 B | 41 s | 301,809,848 | 3.7 GB |
| `bindings`, checked | 2728 B | 3829 B | 56 s | 400,716,488 | 3.8 GB |
| `trap`, unchecked | 5168 B | 5433 B | 178 s | 1,156,009,907 | 5.6 GB |
| `bindings`, unchecked | 4568 B | 7962 B | 222 s | 1,323,802,463 | 5.9 GB |
| eleven additions, checked | 3240 B | 10064 B | 148 s | 1,102,550,681 | 9.2 GB |
| `twelve_site_last_trap`, unchecked | 11376 B | 35869 B | not decided | | 52.8 GB |

Of the programs under `tests/slice0`, `bindings` has the largest image and certificate on the checked route,
the one `concrete build` runs, and `twelve_site_last_trap` on the unchecked one.

**The check does not fit every image (ISS-0201).** On `twelve_site_last_trap` the kernel stopped in
`imageChecked` at `kernelBudget`, which is per declaration, after 15 minutes, so the verdict is `undecided`,
which the commands report as incomplete. `concrete build` does not publish that image: the checked route
refuses the program, whose last addition overflows. "Eleven additions" is the same program returning `k`
instead, which the checked route accepts; no file of the tree holds it. Its check passes, at 9.2 GB, above the
8.7 GB of the build's own term on `answer`. Nothing bounds the cost of the check. Accepted programs written
for the measurement (2026-12-17 at 7691d834e, checked route), adding ones either in one `return` expression
("sum") or with one `let` for each addition ("lets"):

| additions | image | kernel time | peak |
|---|---|---|---|
| 12, sum | 3304 B | 159 s | 8.8 GB |
| 12, lets | 3304 B | 183 s | 10.3 GB |
| 16, lets | 3560 B | 240 s | 13.9 GB |
| 20, sum | 3816 B | 319 s | 15.9 GB |
| 20, lets | 3816 B | 349 s | 17.7 GB |
| 24, lets | 4072 B | 450 s | 22.1 GB |
| 32, sum | 4584 B | 683 s | 33.5 GB |
| 32, lets | | not decided, in `imageHashed` | 33.5 GB before it |

So `concrete build` publishes images this check does not decide. The heartbeats in the table are the thread's (`IO.getNumHeartbeats`), which
run ahead of the count the kernel compares with the budget, so they are not a fraction of it.
-/

open Lean

namespace Concrete.Native.LcbImageCommand

open Concrete Concrete.NativeImage Concrete.Native.Verify Concrete.Native.KernelCheck

/-! ## Literals -/

deriving instance ToExpr for Arm64.RegWidth
deriving instance ToExpr for Arm64.MemWidth
deriving instance ToExpr for Arm64.CondCode
deriving instance ToExpr for Arm64.ShiftType
deriving instance ToExpr for Arm64.ExtendType
deriving instance ToExpr for Arm64.AddSubOp
deriving instance ToExpr for Arm64.LogicalOp
deriving instance ToExpr for Arm64.MoveWideOp
deriving instance ToExpr for Arm64.CondSelectOp
deriving instance ToExpr for Arm64Launch.GReg
deriving instance ToExpr for Arm64Launch.Base
deriving instance ToExpr for Arm64Launch.Form
deriving instance ToExpr for Arm64WriteAll.Backend
deriving instance ToExpr for Arm64Refine.Expected
deriving instance ToExpr for Arm64Check.Ending
deriving instance ToExpr for Arm64Check.Certificate
deriving instance ToExpr for ElfSymbols.Symbol

def routeExpr : Interfaces.Route → Expr
  | .checked => mkConst ``Interfaces.Route.checked
  | .unchecked => mkConst ``Interfaces.Route.unchecked

def readExpr (p : LCBImageRead) : Expr :=
  mkAppN (mkConst ``LCBImageRead.mk) #[targetExpr p.target, routeExpr p.route, blobExpr p.sourcePath,
    blobExpr p.source, optionExpr (mkConst ``Blob) (p.manifest.map blobExpr), blobExpr p.inventory,
    blobExpr p.certificate,
    mkApp2 (mkConst ``Elf64.LEBytes.mk) (.lit (.natVal p.image.value)) (.lit (.natVal p.image.length))]

def hintsExpr (h : LCBImageHints) : Expr :=
  mkAppN (mkConst ``LCBImageHints.mk) #[toExpr h.certificate, blobExpr h.executable, blobExpr h.inventory,
    blobExpr h.source, blobExpr h.sha256, toExpr h.body, toExpr h.ret, toExpr h.word, toExpr h.diagnostics]

/-! ## The hints -/

/-- The hints for a read (header). -/
def hintsOf (p : LCBImageRead) : LCBImageHints :=
  let file := (CertificateFile.parse p.certificate.bytes).toOption
  let digest (f : CertificateFile.Binding → ByteArray) : Blob :=
    Blob.of ((file.map (f ·.binding)).getD .empty).data.toList
  let site := (Arm64Claim.callSiteWith p.image.length p.image.get).getD (⟨[], 0, 0, 0⟩, 0#64)
  { certificate := (file.map (·.certificate)).getD ⟨⟨0, []⟩, 0, 0, [], .stop⟩
    executable := digest (·.image.bytes)
    inventory := digest (·.inventory.bytes)
    source := digest (·.source.bytes)
    sha256 := Blob.of ((CertificateFile.listedDigest p.image).getD .empty).data.toList
    body := site.1
    ret := site.2
    word := (ReturnCheck.returnsCheck p.image).getD 0
    diagnostics := ((Arm64Claim.linkedTableWith p.image.length p.image.get).bind
      (·.mapM ReturnCheck.lineText)).getD [] }

/-! ## Naming a refusal -/

/-- The reason of an image certified for another backend than LCB. -/
def notLcb : String := "the image's code does not show the LCB backend"

/-- A check the image fails, found by compiled code in the order of `Verify.lcbImage`: the certificate the
producer writes for the image (`CertificateFile.issue`), that it is the published one, that the image's
code shows the LCB backend, and the registered run and the image checks against it
(`NativeImage.Receipt.imageChecks`). -/
def reason (p : LCBImageRead) : String :=
  match p.bytes.load with
  | .error e => e.render
  | .ok loaded =>
    match CertificateFile.issue p.image (p.claim loaded) with
    | .error e => (NativeImage.Receipt.Refusal.certificate e).render
    | .ok text =>
      if text ≠ p.certificate.bytes then NativeImage.Receipt.Refusal.undetermined.render
      else if NativeImage.ImageBackend.imageBackend p.image ≠ some .lcb then notLcb
      else
        match Driver.carriers (Driver.production (lcbProfileOf p.target loaded)) p.route
            loaded.input.stageSource with
        | .error _ => NativeImage.Receipt.Refusal.run.render
        | .ok c =>
          match NativeImage.Receipt.imageChecks (imageProfileOf p.target loaded []) loaded.input
              (c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)) (Arm64Claim.bytesOf p.image) with
          | .error e => e.render
          | .ok () => "the compiled diagnosis names no failed check"

/-! ## The kernel check -/

/-- The pieces' terms, in the order of `Verify.Pieces`: those before the arms of the table, the `arms`
arms, and those after. Each has its definition's name, with the profile or the arm it is of. -/
def pieces (p h : Expr) (arms : Nat) : List (Name × Expr) × List (Name × Expr) × List (Name × Expr) :=
  let piece (name : Name) : Name × Expr := (name, mkApp2 (mkConst name) p h)
  let returns (profile : Name) : Name × Expr :=
    (``imageReturns ++ profile.componentsRev.head!, mkApp3 (mkConst ``imageReturns) p h (mkConst profile))
  ([(``imageShown, mkApp (mkConst ``imageShown) p), piece ``imageWritten, piece ``imageDerived,
      piece ``imageChecked, piece ``imageClaimed,
      piece ``imageSite, returns ``Elf64.aarch64Linux, returns ``Elf64.aarch64Linux16k,
      returns ``Elf64.aarch64Linux64k],
    (List.range arms).map fun i =>
      (``imageArm ++ Name.mkSimple s!"arm{i}", mkApp3 (mkConst ``imageArm) p h (mkRawNatLit i)),
    [piece ``imageRun, piece ``imageListed,
      piece ``imageSourceDigests, piece ``imageDigested, piece ``imageHashed])

/-- What the kernel did with the image's theorem: checked it, at the summed cost of the pieces and the
theorem; refused the piece named; or did not decide it within its limits. -/
inductive Verdict where
  | checked (cost : Cost)
  | refused (piece : Name)
  | undecided (reason : String)

/-- **Have the kernel check `Verify.lcbImage p = true`** in `env` with the hints `h`: each piece as a
declaration of its own, the arms of the table one by one (`Verify.Arms`), then the theorem from them.
`onPiece` is told each piece's cost. -/
def check (env : Environment) (p : LCBImageRead) (h : LCBImageHints)
    (onPiece : Name → Cost → IO Unit := fun _ _ => pure ()) : IO Verdict := do
  let read := readExpr p
  let hints := hintsExpr h
  let theoremName := `Concrete.Native.LcbImageCommand.verifiedLcbImage
  let (before, arms, after) := pieces read hints (h.diagnostics.length + 1)
  let mut env := env
  let mut proofs := #[]
  let mut total : Cost := ⟨0, 0⟩
  for (piece, term) in before ++ arms ++ after do
    let name := theoremName ++ piece
    match ← kernelCheck env name term with
    | .checked cost next =>
      onPiece piece cost
      total := total.add cost
      env := next
      proofs := proofs.push (mkConst name)
    | .refused => return .refused piece
    | .undecided reason => return .undecided s!"{piece}: {reason}"
  let table := arms.zipIdx.foldl (init := mkConst ``True.intro) fun proof ((_, arm), i) =>
    mkApp4 (mkConst ``And.intro) (mkApp3 (mkConst ``Arms) read hints (mkRawNatLit i)) (isTrue arm) proof
      proofs[before.length + i]!
  proofs := #[read, hints] ++ proofs.extract 0 before.length ++ #[table] ++
    proofs.extract (before.length + arms.length) proofs.size
  let proof := mkApp3 (mkConst ``lcbImage_of) read hints (mkAppN (mkConst ``Pieces.mk) proofs)
  match ← kernelAdd env theoremName (isTrue (mkApp (mkConst ``lcbImage) read)) proof with
  | .checked cost _ =>
    onPiece ``lcbImage cost
    return .checked (total.add cost)
  | .refused => return .refused ``lcbImage
  | .undecided reason => return .undecided s!"{``lcbImage}: {reason}"

end Concrete.Native.LcbImageCommand
