import Concrete.Native.Verify
import Concrete.NativeImage.Receipt

/-!
# The term that has the kernel check a published LCB image (R-0754)

`lcbImage p = true` states that the final-image checks accept the exact bytes of a published
`lcb.exe` for its source, project, route and target: `p` (`LCBImageRead`) holds the published files as
literals and the selection's route, path and target. `concrete verify` has the Lean kernel check it
(`Concrete.Native.LcbImageCommand`) for every publication that holds `lcb.image-receipt`, and the
development CLI's `concrete verify-image` for every LCB image its compiled verifier accepts, so the
acceptance of that image does not rest on compiled code.

**What `lcbImage` evaluates**, all of it from `p`:

1. the source's path and bytes and the manifest's bytes load (`Driver.BuildBytes.load`), giving the
   input, the project's identity and the SSA work limit;
2. the published `lcb.cert` is the text `CertificateFile.issue` writes for the image under that
   source, project, route and the published inventory: the certificate the image's bytes determine,
   accepted by `Arm64Check.check`, bound to the image's, the inventory's and the source's digests and to
   the backend the image's code shows;
3. that backend is LCB (`ImageBackend.imageBackend`): the certificate's writer takes either backend, so
   step 2 alone accepts an image whose code shows LLVM's `write_all`, with an inventory that names it
   `llvm.exe`;
4. the registered run of the source on the route succeeds at the production profile, and the checks of
   the image against its output accept (`ImageReplay.replayCheckOn`, `ReturnCheck.wordsCheck`): the
   checks `NativeImage.Receipt.issue` makes of a traced image (`NativeImage.Receipt.imageChecks`).

**What it establishes.** `lcbImage_sound`: the source-to-image correspondence (`Chain.SourceImage`)
and O-IW at the image, from the bytes read, for the published file, whose code shows the LCB backend.
`lcbImage_of_issue`: the term holds of every build the producer gives an image-validated receipt, so it
is not stronger than the producer.

**What it does not cover.** The receipt file `lcb.image-receipt` itself (its digests, graph and tool
pins) is compared by compiled code with the one the verifier derives (`Reproduce.checkImageRecords`);
the term does not read it. That the literals are the published files' bytes is the clause of
`P_lean_runtime` and `P_lean_compiler` that `Concrete.Native.Verify` states for its terms.

**How the kernel decides it** (`lcbImage_of`). Evaluated as written, the term makes the kernel compute
the certificate, the run's output and the digests again at each place they are used: on the `trap`
image it did not finish in eight minutes and 78 GB. So the proof goes through `pieces`: each compares one
computed value with a literal (`LCBImageHints`) or runs one check on literals, and is a declaration of
its own, whose memory the kernel frees before the next. The hints are untrusted: every piece is a closed
Boolean the kernel evaluates, and `lcbImage_of` derives `lcbImage p = true`, which names no hint, from
any hints whose pieces hold.
-/

namespace Concrete.Native.Verify

open Concrete Concrete.ImageTheorem Concrete.NativeImage
open Concrete.NativeImage.Elf64 (LEBytes arm64Profiles parseWith readLEFrom)
open Concrete.NativeImage.Arm64Claim (callSiteIn callSiteWith endsAt linkedTableWith returnState
  siteExtents siteLine tableLines)
open Concrete.NativeImage.ImageReplay (replayCheckOn referenceLaunch sourceReads)
open Concrete.NativeImage.LaunchWitness (provisioned)
open Concrete.NativeImage.ReturnCheck (wordsCheck returnsWordIn retOutside bodyWord)
open Concrete.Evidence (Digest)
open ConcreteSpec.StageInterface

/-! ## The statement -/

/-- What `concrete verify` reads of a published LCB image: its target and route, the source's path,
bytes and manifest, the published inventory (`lcb.link.sha256`), certificate (`lcb.cert`) and image
(`lcb.exe`), the last as one little-endian number (`LEBytes.ofByteArray`), which the checks read. -/
structure LCBImageRead where
  target : Backend.LCB.Target
  route : Interfaces.Route
  sourcePath : Blob
  source : Blob
  manifest : Option Blob
  inventory : Blob
  certificate : Blob
  image : LEBytes

/-- The bytes the build read. -/
def LCBImageRead.bytes (p : LCBImageRead) : Driver.BuildBytes :=
  ⟨p.sourcePath.array, p.manifest.map Blob.array, p.source.array⟩

/-- What the certificate is checked against. -/
def LCBImageRead.claim (p : LCBImageRead) (loaded : Driver.Loaded) : CertificateFile.Claim :=
  ⟨p.route, loaded.input, loaded.resolution.identity, p.inventory.bytes⟩

/-- The LCB production profile of a loaded project at a target. -/
abbrev lcbProfileOf (target : Backend.LCB.Target) (loaded : Driver.Loaded) : Interfaces.Profile :=
  Driver.productionProfile .lcb target (Driver.ssaWorkOf loaded.resolution.settings)
    (Driver.imageStackBytesOf loaded.resolution.settings)

/-- The image checks' native profile, with tool pins `tools`, which no image check reads. -/
abbrev imageProfileOf (target : Backend.LCB.Target) (loaded : Driver.Loaded) (tools : List ToolInvocation) :
    ImageTheorem.Profile :=
  ⟨target, Driver.productionBIRSlots, Driver.imageStackBytesOf loaded.resolution.settings,
    Driver.ssaWorkOf loaded.resolution.settings, tools⟩

/-- **The term `concrete verify` has the kernel check of a published LCB image** (header). -/
def lcbImage (p : LCBImageRead) : Bool :=
  match p.bytes.load with
  | .error _ => false
  | .ok loaded =>
    (match CertificateFile.issue p.image (p.claim loaded) with
      | .ok text => decide (text = p.certificate.bytes)
      | .error _ => false) &&
    decide (ImageBackend.imageBackend p.image = some .lcb) &&
    match Driver.carriers (Driver.production (lcbProfileOf p.target loaded)) p.route loaded.input.stageSource with
    | .error _ => false
    | .ok c =>
      wordsCheck (c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)) p.image &&
        replayCheckOn (imageProfileOf p.target loaded []) loaded.input p.image

/-! ## What acceptance establishes -/

/-- **What an accepted term says of the file it read**: the bytes load, the published certificate is the
one the producer writes for the file, the file's code shows the LCB backend, and the producer's checks of
an image (`Receipt.imageChecks`) accept the file against the registered run's output, whatever the tool pins. -/
theorem lcbImage_checks {p : LCBImageRead} (accepted : lcbImage p = true) {file : ByteArray}
    (read : p.image = LEBytes.ofByteArray file) :
    ∃ loaded, p.bytes.load = .ok loaded ∧
      CertificateFile.issue (LEBytes.ofByteArray file) (p.claim loaded) = .ok p.certificate.bytes ∧
      ImageBackend.imageBackend (LEBytes.ofByteArray file) = some .lcb ∧
      ∃ c, Driver.carriers (Driver.production (lcbProfileOf p.target loaded)) p.route
          loaded.input.stageSource = .ok c ∧
        ∀ tools, NativeImage.Receipt.imageChecks (imageProfileOf p.target loaded tools) loaded.input
          (c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)) file = .ok () := by
  unfold lcbImage at accepted
  split at accepted
  · cases accepted
  next loaded load =>
  obtain ⟨certified, accepted⟩ := Bool.and_eq_true_iff.mp accepted
  obtain ⟨certified, shown⟩ := Bool.and_eq_true_iff.mp certified
  split at certified
  case h_2 => cases certified
  next text issued =>
  split at accepted
  · cases accepted
  next c ran =>
  obtain ⟨words, replay⟩ := Bool.and_eq_true_iff.mp accepted
  rw [read] at issued shown words replay
  exact ⟨loaded, load, of_decide_eq_true certified ▸ issued, of_decide_eq_true shown, c, ran, fun tools =>
    NativeImage.Receipt.imageChecks_ok.mpr ⟨words, replay⟩⟩

/-- **An accepted term is the end-to-end claim of the published image, from the bytes read.** For every
file whose bytes the term read: the path is admitted, the manifest's bytes resolve, the registered run
from those bytes succeeds, the published certificate is the one the producer writes for the file, the file's
code shows the LCB backend, and under the registered reference and policy of the target, with any tool
pins and intermediate views, the source program of those bytes corresponds with the file (`Chain.SourceImage`); and the file satisfies
O-IW for the run's output (`Arm64Claim.ImageReturnWords`). It is `Receipt.issue_bytes_image` and
`Receipt.issue_returnWords` without the premise that the compiled producer gave a receipt. -/
theorem lcbImage_sound {p : LCBImageRead} (accepted : lcbImage p = true) {file : ByteArray}
    (read : p.image = LEBytes.ofByteArray file) :
    ∃ path loaded,
      ConcreteSpec.Core.SourcePath.parse (.ofBytes p.sourcePath.array.data.toList) = .ok path ∧
      Driver.conFile path = true ∧
      Driver.Project.resolve (p.manifest.map Blob.array) = .ok loaded.resolution ∧
      CertificateFile.issue (LEBytes.ofByteArray file) (p.claim loaded) = .ok p.certificate.bytes ∧
      ImageBackend.imageBackend (LEBytes.ofByteArray file) = some .lcb ∧
      ∃ output : Interfaces.LCBInput (lcbProfileOf p.target loaded),
        p.bytes.run .lcb p.route p.target = .ok ⟨loaded.resolution, output⟩ ∧
        (∃ reg, nativeReference p.target = some reg ∧
          ∀ tools, ∀ views : NativeModels reg.Env (imageProfileOf p.target loaded tools) reg.reference,
            Chain.SourceImage (reg.policy.models views) (Driver.production (lcbProfileOf p.target loaded))
              (p.bytes.stageSource path) file) ∧
        ∃ aarch64 : p.target = .aarch64Linux,
          ∀ tools, ∀ views : Arm64Claim.Models (imageProfileOf p.target loaded tools) aarch64,
            Arm64Claim.ImageReturnWords views output file := by
  obtain ⟨loaded, load, issued, shown, c, ran, checked⟩ := lcbImage_checks accepted read
  obtain ⟨path, parsed, con, resolved, source⟩ := Driver.BuildBytes.load_ok load
  have run : Driver.run (Driver.production (lcbProfileOf p.target loaded)) p.route loaded.input.stageSource =
      .ok c.output := by
    rw [← Driver.carriers_output, ran]; rfl
  have image := fun tools => NativeImage.Receipt.imageChecks_sourceImage ran (checked tools)
  have words := fun tools => NativeImage.Receipt.imageChecks_returnWords ran (checked tools)
  obtain ⟨reg, found, -⟩ := image []
  refine ⟨path, loaded, parsed, con, resolved, issued, shown, c.output, Driver.BuildBytes.run_of_load load run,
    ⟨reg, found, fun tools views => ?_⟩, (words []).1, fun tools views => (words tools).2 views⟩
  obtain ⟨reg', found', claim⟩ := image tools
  cases found.symm.trans found'
  exact source ▸ claim views

/-! ## The pieces the kernel evaluates -/

/-- The values the command hands the kernel beside the read, each checked against what the read
determines (`Pieces`): the certificate and the binding's digests, the image's raw SHA-256, the call
site, the word its body returns and the diagnostics of its trap table. -/
structure LCBImageHints where
  certificate : Arm64Check.Certificate
  executable : Blob
  inventory : Blob
  source : Blob
  sha256 : Blob
  body : ElfSymbols.Symbol
  ret : BitVec 64
  word : Nat
  diagnostics : List String

/-- `test` of what the bytes load. -/
def LCBImageRead.whenLoaded (p : LCBImageRead) (test : Driver.Loaded → Bool) : Bool :=
  match p.bytes.load with
  | .error _ => false
  | .ok loaded => test loaded

/-- The binding of the certificate, with the hinted digests. -/
def LCBImageHints.binding (h : LCBImageHints) (p : LCBImageRead) (loaded : Driver.Loaded) :
    Option CertificateFile.Binding := do
  pure ⟨← digestOf .executable h.executable, .aarch64Linux, CertificateFile.checkedProfiles, .lcb,
    ← digestOf .inventory h.inventory, p.route, ← digestOf .source h.source,
    loaded.input.path.toUTF8.data.toList, loaded.resolution.identity, none⟩

/-- The published certificate is the writer's text of the hinted certificate under the binding of
the hinted digests. -/
def imageWritten (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  p.whenLoaded fun loaded =>
    match h.binding p loaded with
    | some b => decide (CertificateFile.write ⟨b, h.certificate⟩ = p.certificate.bytes)
    | none => false

/-- The source's and the inventory's digests. -/
def imageSourceDigests (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  p.whenLoaded fun loaded =>
    decide (Digest.shaList .source loaded.input.source.data.toList = digestOf .source h.source) &&
      decide (Digest.shaList .inventory p.inventory.bytes = digestOf .inventory h.inventory)

/-- The image's digest. -/
def imageDigested (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  decide (CertificateFile.imageDigest p.image = digestOf .executable h.executable)

/-- The image's raw SHA-256. -/
def imageHashed (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  decide (CertificateFile.listedDigest p.image = some h.sha256.array)

/-- The inventory lists the image's SHA-256 as `lcb.exe` and not as `llvm.exe`. -/
def imageListed (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  decide (CertificateFile.Lists p.inventory.bytes (CertificateFile.inventoryLineOf h.sha256.array .lcb)) &&
    !decide (CertificateFile.Lists p.inventory.bytes (CertificateFile.inventoryLineOf h.sha256.array .llvm))

/-- The image's code shows the LCB backend. -/
def imageShown (p : LCBImageRead) : Bool := decide (ImageBackend.imageBackend p.image = some .lcb)

/-- The image's bytes determine the hinted certificate. -/
def imageDerived (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  decide (Arm64Check.certificateOf p.image = some h.certificate)

/-- The final-image checker accepts the image with the hinted certificate. -/
def imageChecked (p : LCBImageRead) (h : LCBImageHints) : Bool := Arm64Check.check p.image h.certificate

/-- The target, the certificate's ending, its window within the project's image stack budget, its expected
observation and the reference launch. -/
def imageClaimed (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  decide (p.target = .aarch64Linux) && CertificateFile.endingAgrees .lcb h.certificate.ending &&
    provisioned Elf64.aarch64Linux p.image h.certificate referenceLaunch &&
    p.whenLoaded fun loaded =>
      decide (h.certificate.window ≤ Driver.imageStackBytesOf loaded.resolution.settings) &&
      match Certificate.frontend loaded.input with
      | some program => sourceReads loaded.input program h.certificate
      | none => false

/-- The registered run succeeds, its trap sites resolve to the hinted diagnostics and its LCB body
returns the hinted word. -/
def imageRun (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  p.whenLoaded fun loaded =>
    Driver.KernelEval.carriersTest (Driver.production (lcbProfileOf p.target loaded)) p.route
      loaded.input.stageSource fun c =>
        decide ((c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)).sites.toList.mapM
          (·.diagnosticLine loaded.input.stageSource.project) = some h.diagnostics) &&
        decide (bodyWord (c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)).body = some h.word)

/-- **One arm of the image's trap table**: the table has as many lines as there are hinted diagnostics,
and from the reference run's return from the body, the handler writes the `i`-th diagnostic for the word
`256 + i`, or, after the last, aborts. Its own term for each arm: the kernel computes the state at the
return again for each, so one term of a whole table holds them all in memory. -/
def imageArm (p : LCBImageRead) (h : LCBImageHints) (i : Nat) : Bool :=
  match parseWith Elf64.aarch64Linux p.image.length (readLEFrom p.image.get),
      ElfSymbols.table p.image.length p.image.get with
  | .ok headers, some t =>
    match callSiteIn headers p.image.get t, siteExtents t with
    | some (body, ret), some sites =>
      decide (sites.length = h.diagnostics.length) &&
        match returnState headers p.image.get body ret with
        | some q =>
          match sites.zipIdx[i]?, (tableLines h.diagnostics)[i]? with
          | some site, some line => decide (siteLine q site = some line)
          | none, none => endsAt q i
          | _, _ => false
        | none => false
    | _, _ => false
  | _, _ => false

/-- The first `n` arms. -/
def Arms (p : LCBImageRead) (h : LCBImageHints) : Nat → Prop
  | 0 => True
  | n + 1 => Arms p h n ∧ imageArm p h n = true

/-- The image's call site is the hinted one. -/
def imageSite (p : LCBImageRead) (h : LCBImageHints) : Bool :=
  decide (callSiteWith p.image.length p.image.get = some (h.body, h.ret)) && retOutside h.body h.ret

/-- Under one profile, the image's body returns the hinted word at the call site. -/
def imageReturns (p : LCBImageRead) (h : LCBImageHints) (profile : Elf64.Profile) : Bool :=
  decide (returnsWordIn p.image h.certificate.window h.body h.ret profile = some h.word)

/-- **The pieces**, in the order the commands have the kernel check them: the backend, the certificate and
the checks of the image first, the digests of its bytes last. The order is not by cost: `imageShown`, the
first, is the most expensive piece. -/
structure Pieces (p : LCBImageRead) (h : LCBImageHints) : Prop where
  shown : imageShown p = true
  written : imageWritten p h = true
  derived : imageDerived p h = true
  checked : imageChecked p h = true
  claimed : imageClaimed p h = true
  site : imageSite p h = true
  returns4k : imageReturns p h Elf64.aarch64Linux = true
  returns16k : imageReturns p h Elf64.aarch64Linux16k = true
  returns64k : imageReturns p h Elf64.aarch64Linux64k = true
  arms : Arms p h (h.diagnostics.length + 1)
  run : imageRun p h = true
  listed : imageListed p h = true
  sourceDigests : imageSourceDigests p h = true
  digested : imageDigested p h = true
  hashed : imageHashed p h = true

theorem whenLoaded_ok {p : LCBImageRead} {loaded : Driver.Loaded} (load : p.bytes.load = .ok loaded)
    (test : Driver.Loaded → Bool) : p.whenLoaded test = test loaded := by
  unfold LCBImageRead.whenLoaded
  rw [load]

/-- The text of a line's own bytes is the line. -/
theorem lineText_toUTF8 (s : String) : ReturnCheck.lineText s.toUTF8.data.toList = some s := by
  unfold ReturnCheck.lineText String.fromUTF8?
  exact dite_eq_left (show (⟨s.toUTF8.data.toList.toArray⟩ : ByteArray).IsValidUTF8 from s.isValidUTF8)

/-- The lines of a table are the text of its diagnostics. -/
theorem lineText_tableLines : ∀ diagnostics : List String,
    (tableLines diagnostics).mapM ReturnCheck.lineText = some diagnostics
  | [] => rfl
  | s :: rest => by
    have tail := lineText_tableLines rest
    unfold tableLines at tail ⊢
    simp only [List.map_cons, List.mapM_cons, lineText_toUTF8, tail]
    rfl

theorem arms_lt {p : LCBImageRead} {h : LCBImageHints} : ∀ {n : Nat}, Arms p h n → ∀ i < n, imageArm p h i = true
  | 0, _, _, lt => absurd lt (Nat.not_lt_zero _)
  | n + 1, arms, i, lt => by
    rcases Nat.lt_succ_iff_lt_or_eq.mp lt with lt | rfl
    · exact arms_lt arms.1 i lt
    · exact arms.2

theorem mapM_of_getElem {α β : Type} {f : α → Option β} : ∀ {l : List α} {r : List β}, l.length = r.length →
    (∀ (i : Nat) a b, l[i]? = some a → r[i]? = some b → f a = some b) → l.mapM f = some r
  | [], [], _, _ => rfl
  | a :: l, b :: r, same, each => by
    have tail := mapM_of_getElem (Nat.succ.inj same) fun i a' b' ha hb => each (i + 1) a' b' ha hb
    simp only [List.mapM_cons, each 0 a b rfl rfl, tail]
    rfl

/-- **Every arm accepted is the table**: the image's linked table holds the hinted diagnostics. -/
theorem linkedTable_of_arms {p : LCBImageRead} {h : LCBImageHints} (arms : Arms p h (h.diagnostics.length + 1)) :
    linkedTableWith p.image.length p.image.get = some (tableLines h.diagnostics) := by
  have each := arms_lt arms
  have last := each _ (Nat.lt_succ_self _)
  unfold imageArm at each last
  unfold linkedTableWith
  split at last
  case h_2 => cases last
  next headers t parsed symbols =>
  simp only [parsed, symbols] at each ⊢
  split at last
  case h_2 => cases last
  next body ret sites called extents =>
  simp only [called, extents, Bool.and_eq_true, decide_eq_true_eq] at each
  obtain ⟨count, last⟩ := Bool.and_eq_true_iff.mp last
  replace count := of_decide_eq_true count
  split at last
  case h_2 => cases last
  next q returned =>
  simp only [returned] at each
  have lines : sites.zipIdx.mapM (siteLine q) = some (tableLines h.diagnostics) :=
    mapM_of_getElem (by simp [tableLines, count]) fun i site line hsite hline => by
      have lt : i < h.diagnostics.length := by
        have := (List.getElem?_eq_some_iff.mp hline).1
        simpa [tableLines] using this
      have arm := (each i (Nat.lt_succ_of_lt lt)).2
      simp only [hsite, hline, decide_eq_true_eq] at arm
      exact arm
  have ended : endsAt q sites.length = true := by
    rw [List.getElem?_eq_none (by simp [count]), List.getElem?_eq_none (by simp [tableLines])] at last
    rw [count]
    exact last
  unfold Arm64Claim.linkedTableIn
  simp only [called, extents, returned, lines, ended, bind, Option.bind, ite_true]

/-- **The pieces give the term**, for any hints. -/
theorem lcbImage_of {p : LCBImageRead} {h : LCBImageHints} (k : Pieces p h) : lcbImage p = true := by
  obtain ⟨loaded, load⟩ : ∃ loaded, p.bytes.load = .ok loaded := by
    have w := k.written
    unfold imageWritten LCBImageRead.whenLoaded at w
    split at w
    · cases w
    next loaded load => exact ⟨loaded, load⟩
  have written := k.written
  have digests := k.sourceDigests
  have claimed := k.claimed
  have run := k.run
  unfold imageWritten at written
  unfold imageSourceDigests at digests
  unfold imageClaimed at claimed
  unfold imageRun at run
  rw [whenLoaded_ok load] at written digests claimed run
  simp only [Bool.and_eq_true, decide_eq_true_eq] at digests claimed
  obtain ⟨⟨⟨aarch64, ending⟩, launch⟩, window, observed⟩ := claimed
  have derived := of_decide_eq_true k.derived
  have checked : Arm64Check.check p.image h.certificate = true := k.checked
  split at observed
  case h_2 => cases observed
  next program frontend =>
  -- The certificate file.
  have issued : CertificateFile.issue p.image (p.claim loaded) = .ok p.certificate.bytes := by
    split at written
    case h_2 => cases written
    next b bound =>
    unfold LCBImageHints.binding at bound
    simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at bound
    obtain ⟨d, hd, i, hi, s, hs, rfl⟩ := bound
    have listed := k.listed
    unfold imageListed at listed
    simp only [Bool.and_eq_true, decide_eq_true_eq, Bool.not_eq_true', decide_eq_false_iff_not] at listed
    have named : CertificateFile.listedBackend p.image p.inventory.bytes = some .lcb := by
      unfold CertificateFile.listedBackend
      rw [of_decide_eq_true k.hashed]
      simp [listed.1, listed.2]
    have bound := CertificateFile.bindingOf_ok_of (route := p.route) (project := loaded.resolution.identity)
      ((of_decide_eq_true k.digested).trans hd) (digests.2.trans hi) (digests.1.trans hs)
      (of_decide_eq_true k.shown) named
    rw [show p.claim loaded = ⟨p.route, loaded.input, loaded.resolution.identity, p.inventory.bytes⟩ from rfl,
      CertificateFile.issue_eq derived bound,
      CertificateFile.certificateChecks_eq ending checked frontend, observed]
    exact congrArg Except.ok (of_decide_eq_true written)
  -- The run.
  obtain ⟨c, ran, run⟩ := Driver.KernelEval.carriers_of_test run
  simp only [Bool.and_eq_true, decide_eq_true_eq] at run
  have table : ReturnCheck.tableCheckWith
      (c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)).runtimeInput p.image.length p.image.get = true :=
    ReturnCheck.tableCheck_of (linkedTable_of_arms k.arms) (lineText_tableLines _)
      (NativeImage.Receipt.runtimeInput_of_lines ran run.1)
  have site := k.site
  unfold imageSite at site
  simp only [Bool.and_eq_true, decide_eq_true_eq] at site
  have returns : ReturnCheck.returnsCheck p.image = some h.word := by
    rw [ReturnCheck.returnsCheck_eq derived checked, site.1]
    simp [site.2, arm64Profiles, of_decide_eq_true k.returns4k, of_decide_eq_true k.returns16k,
      of_decide_eq_true k.returns64k]
  have words : wordsCheck (c.output : Interfaces.LCBInput (lcbProfileOf p.target loaded)) p.image = true := by
    unfold wordsCheck
    rw [table, ReturnCheck.simulateCheck_of returns run.2]
    rfl
  have replay : replayCheckOn (imageProfileOf p.target loaded []) loaded.input p.image = true := by
    unfold replayCheckOn ImageReplay.claimChecks
    simp [aarch64, derived, frontend, checked, window, observed, launch]
  unfold lcbImage
  simp only [load, issued, of_decide_eq_true k.shown, ran, words, replay, decide_true, Bool.and_self]

/-! ## The producer's builds -/

/-- **The term holds of every build with an image-validated receipt**: for the bytes a selection was
loaded from, every trace and certificate file for which `NativeImage.Receipt.issue` gives a file, the
term of the traced image, the certificate and the published inventory is true. -/
theorem lcbImage_of_issue {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : NativeImage.Receipt.issue env policy cwd s trace text = .ok file) :
    ∃ c plan, NativeImage.Receipt.traced policy cwd s trace = .ok (c, plan) ∧
      ∀ p : LCBImageRead, p.bytes.load = .ok s.loaded → p.target = s.target → p.route = s.route →
        p.inventory.bytes = (trace.inventory plan).toUTF8.data.toList → p.certificate.bytes = text →
        p.image = LEBytes.ofByteArray trace.lcbBuild.image → lcbImage p = true := by
  obtain ⟨c, plan, traced, ⟨cert, derived, verified⟩, checked, -⟩ := NativeImage.Receipt.issue_ok issued
  refine ⟨c, plan, traced, ?_⟩
  rintro ⟨target, route, path, source, manifest, inventory, certificate, image⟩ load same same' listed written linked
  dsimp only at same same' listed written linked
  subst same same' linked
  have wrote := CertificateFile.issue_of_verify derived verified
  obtain ⟨ran, -, -⟩ := NativeImage.Receipt.traced_ok traced
  obtain ⟨words, replay⟩ := NativeImage.Receipt.imageChecks_ok.mp checked
  have claim : (LCBImageRead.mk s.target s.route path source manifest inventory certificate
      (LEBytes.ofByteArray trace.lcbBuild.image)).claim s.loaded =
        NativeImage.Receipt.claimOf s plan trace := by
    unfold LCBImageRead.claim NativeImage.Receipt.claimOf
    rw [listed]
  have ran' : Driver.carriers (Driver.production (lcbProfileOf s.target s.loaded)) s.route
      s.loaded.input.stageSource = .ok c := ran
  have replay' : replayCheckOn (imageProfileOf s.target s.loaded []) s.loaded.input
      (LEBytes.ofByteArray trace.lcbBuild.image) = true := replay
  unfold lcbImage
  simp only [load, claim, wrote, written, NativeImage.Receipt.issue_backend issued, ran', replay',
    decide_true, Bool.true_and, Bool.and_true]
  exact words

end Concrete.Native.Verify
