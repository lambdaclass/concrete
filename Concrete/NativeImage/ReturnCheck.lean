import Concrete.NativeImage.ImageReplay
import Concrete.NativeImage.RuntimeTable

/-!
# O-IW at the checked image: the call site, the table and the reach (R-0754, milestone 3, part A)

`returnCheck runtimeInput bytes` checks, from an image's exact bytes and the runtime input of a
registered output, sufficient conditions for the parts of O-IW at the image
(`Arm64Claim.ImageReturnWords`) that are read off the image without the body simulation. Acceptance
implies those parts (`returnCheck_sound`); the check does not decide them, and an image that has them
may still be refused (for instance, one whose reference run needs more than `demandFuel` steps).

- **the table** (`tableCheckWith`, plan step 2): the image has a call site (`Arm64Claim.callSite`) and a
  linked table (`Arm64Claim.linkedTable`), each of its lines is UTF-8 text (`lineText`), and the
  runtime input is those lines' rendering (`Backend.Runtime.qbeDiagnostics`). Since the rendering is
  injective (`RuntimeTable.runtimeInput_injective`), every table whose rendering is the runtime input
  is the linked one (`Arm64Claim.TableLinked`, `tableCheck_sound`);
- **the reach** (`reachCheck`, plan step 3): the final-image checker accepts the certificate the bytes
  determine (`Arm64Check.certificateOf`, `Arm64Check.check`); the reference launch
  (`ImageReplay.referenceLaunch`) is admissible for the image and provisions the certificate's
  window (`LaunchWitness.provisioned`); and the reference run under the 4 KiB profile, from the
  reference state with the certificate's window (`Arm64Launch.refState`), reaches a return from the
  image's `concrete_body` into its return site (`Arm64Claim.bodyReturnAt`), with every state up to
  and including that return's covered by the launch argument (`Arm64Launch.stepOk`, `returnStop`).
  `follow_return` carries that run to every state related to the reference state
  (`Arm64Launch.Shifted`), so the reference launch's own execution reaches such a return, and the
  launch is run-ready at the image's stack demand: `Arm64Claim.Reaches` under the registered
  aarch64-linux policy (`reachCheck_sound`).

`imageReturnWords`: for every successful registered run on an LCB profile, an image whose bytes
`returnCheck` accepts against the output's runtime input satisfies O-IW at the image under the
registered policy, given that every return from the image's body into its site simulates the LCB
body (`Arm64Claim.ReturnsSimulate`, owed by plan steps 4 and 5). That premise is the only one the
inputs do not yet discharge.
-/

namespace Concrete.NativeImage.ReturnCheck

open Arm64
open Concrete.ImageTheorem
open Concrete.Interfaces (LCBInput Route Registry)
open Concrete.NativeImage.Elf64 (LEBytes Headers parseWith readLEFrom aarch64Linux arm64Profiles)
open Concrete.NativeImage.LinuxEntry (StackProvision)
open Concrete.NativeImage.Arm64Run (ReadyRun)
open Concrete.NativeImage.Arm64Launch (Shifted Layout stepOk refState imgAt)
open Concrete.NativeImage.Arm64Check (Certificate certificateOf check follow Reached demandFuel)
open Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.LaunchWitness (provisioned vdso0)
open Concrete.NativeImage.ImageReplay (referenceLaunch ready_of_provisioned)
open Concrete.Backend.Runtime (qbeDiagnostics)

/-! ## The table (plan step 2) -/

/-- A line's bytes as text, if they are UTF-8. -/
def lineText (line : List UInt8) : Option String := String.fromUTF8? ⟨line.toArray⟩

theorem lineText_bytes {line : List UInt8} {s : String} (h : lineText line = some s) :
    s.toUTF8.data.toList = line := by
  unfold lineText String.fromUTF8? at h
  split at h
  · cases h; rfl
  · cases h

theorem lineTexts_lines : ∀ {lines : List (List UInt8)} {diagnostics : List String},
    lines.mapM lineText = some diagnostics → tableLines diagnostics = lines
  | [], _, h => by cases h; rfl
  | line :: lines, diagnostics, h => by
    simp only [List.mapM_cons, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
      Option.some.injEq] at h
    obtain ⟨s, hs, rest, hrest, rfl⟩ := h
    simp only [tableLines, List.map_cons] at lineTexts_lines ⊢
    rw [lineText_bytes hs, lineTexts_lines hrest]

/-- **The table check** on the bytes `get` of length `len`: the image's linked table
(`Arm64Claim.linkedTableWith`) is UTF-8 text whose rendering is `runtimeInput`. -/
def tableCheckWith (runtimeInput : ByteArray) (len : Nat) (get : Nat → Option UInt8) : Bool :=
  match linkedTableWith len get with
  | some lines =>
    match lines.mapM lineText with
    | some diagnostics => decide (runtimeInput = (qbeDiagnostics diagnostics).toUTF8)
    | none => false
  | none => false

/-- **The table check accepts** a linked table whose lines are the UTF-8 text `diagnostics` that the
runtime input renders. -/
theorem tableCheck_of {runtimeInput : ByteArray} {len : Nat} {get : Nat → Option UInt8}
    {lines : List (List UInt8)} {diagnostics : List String} (linked : linkedTableWith len get = some lines)
    (texts : lines.mapM lineText = some diagnostics)
    (rendered : runtimeInput = (qbeDiagnostics diagnostics).toUTF8) :
    tableCheckWith runtimeInput len get = true := by
  simp only [tableCheckWith, linked, texts, rendered, decide_true]

/-- A linked table has a call site: `linkedTable` starts from it. -/
theorem callSite_of_linkedTable {len : Nat} {get : Nat → Option UInt8} {lines : List (List UInt8)}
    (h : linkedTableWith len get = some lines) : ∃ body ret, callSiteWith len get = some (body, ret) := by
  unfold linkedTableWith at h
  unfold callSiteWith
  split at h
  · next hh t _ _ =>
    unfold linkedTableIn at h
    cases hc : callSiteIn hh get t with
    | none => rw [hc] at h; cases h
    | some site => exact ⟨site.1, site.2, rfl⟩
  · cases h

/-- **The table check is sound**: the image has a call site, and every table whose rendering is
`runtimeInput` is the table its return handler dispatches. -/
theorem tableCheck_sound {runtimeInput : ByteArray} {len : Nat} {get : Nat → Option UInt8}
    (accepted : tableCheckWith runtimeInput len get = true) :
    (∃ body ret, callSiteWith len get = some (body, ret)) ∧
      ∀ diagnostics, runtimeInput = (qbeDiagnostics diagnostics).toUTF8 →
        linkedTableWith len get = some (tableLines diagnostics) := by
  unfold tableCheckWith at accepted
  split at accepted
  · next lines linked =>
    split at accepted
    · next texts read =>
      rw [decide_eq_true_eq] at accepted
      refine ⟨callSite_of_linkedTable linked, fun diagnostics rendered => ?_⟩
      rw [RuntimeTable.runtimeInput_injective (rendered.symm.trans accepted), linked,
        lineTexts_lines read]
    · cases accepted
  · cases accepted

/-! ## The reach (plan step 3) -/

section Reach

variable {page : Nat} {img : BitVec 64 → Bool} {lo top d : Nat} {body : ElfSymbols.Symbol}
  {ret : BitVec 64}

/-- **The stop test of the reach run**: refuse (`some none`) a state the launch argument does not
cover (`Arm64Launch.stepOk`), stop at a return from `body` into `ret` (`bodyReturnAt`), continue
otherwise. -/
def returnStop (page : Nat) (img : BitVec 64 → Bool) (lo top : Nat) (body : ElfSymbols.Symbol)
    (ret : BitVec 64) (_ : Nat) (s : State) : Option (Option State) :=
  if stepOk img lo top s then (bodyReturnAt page body ret s).map some else some none

/-- **The reach run carries to every related state**: if the reference run followed from `s` stops at
a return from `body` into `ret`, every state related to `s` has an execution, under the launch
premise, to a return from `body` into `ret`. -/
theorem follow_return (L : Layout img lo top d) :
    ∀ {fuel : Nat} {s : State} {code : List (Nat × Arm64Launch.Form)} {low steps : Nat} {q : State}
      {rest : List (Nat × Arm64Launch.Form) × Nat × Nat},
      follow page (returnStop page img lo top body ret) fuel s code low steps =
        some (.stopped (some q), rest) →
      ∀ t, Shifted img lo top d s t → ∃ n p q', ReadyRun page n t p ∧ BodyReturn page body ret p q'
  | fuel, s, code, low, steps, q, rest, h, t, hS => by
    unfold follow at h
    split at h
    · next run =>
      split at h
      · next a hstop =>
        cases h
        unfold returnStop at hstop
        split at hstop
        · next hok =>
          cases hb : bodyReturnAt page body ret s with
          | none => rw [hb] at hstop; cases hstop
          | some q =>
            obtain ⟨hstep, hrun, hlo, hhi, hpc⟩ := bodyReturn_of hb
            obtain ⟨t', ht, hS'⟩ := Arm64Launch.step_fwd L hS hok hstep
            exact ⟨0, t, t', .refl _, ht, by rw [hS.status]; exact hrun, by rw [hS.pc]; exact hlo,
              by rw [hS.pc]; exact hhi, by rw [hS'.pc]; exact hpc⟩
        · cases hstop
      · next hstop =>
        unfold returnStop at hstop
        split at hstop
        · next hok =>
          match fuel, h with
          | fuel + 1, h =>
            simp only at h
            split at h
            · next hdet =>
              split at h
              · next f s' _ hn =>
                obtain ⟨hstep, -, -⟩ := Arm64Run.det_step hdet hn
                obtain ⟨t', ht, hS'⟩ := Arm64Launch.step_fwd L hS hok hstep
                obtain ⟨n, p, q', hr, hret⟩ := follow_return L h t' hS'
                exact ⟨n + 1, p, q', .head ht (hS.ready hok t') hr, hret⟩
              · cases h
            · cases h
        · cases hstop
    · cases h

end Reach

/-- **The reach run** on the parsed headers `h` of the bytes `get`, with the window `window`: the
reference run under the 4 KiB profile, from the reference state with `window` bytes of stack below
`userLimit`, followed (`Arm64Check.follow`, at most `demandFuel` steps) to a return from `body` into
`ret`, with every state up to it covered (`returnStop`). -/
def reachIn (h : Headers) (get : Nat → Option UInt8) (window : Nat) (body : ElfSymbols.Symbol)
    (ret : BitVec 64) : Bool :=
  match follow aarch64Linux.pageSize
      (returnStop aarch64Linux.pageSize (imgAt aarch64Linux h) (aarch64Linux.userLimit - window)
        aarch64Linux.userLimit body ret) demandFuel
      (refState aarch64Linux h get (aarch64Linux.userLimit - window) aarch64Linux.userLimit) []
      aarch64Linux.userLimit 0 with
  | some (.stopped (some _), _) => true
  | _ => false

/-- **The reach check**: the checker accepts the certificate the bytes determine, the reference
launch is admissible and provisions its window, and the reach run from the image's call site
returns. -/
def reachCheck (bytes : LEBytes) : Bool :=
  match certificateOf bytes, parseWith aarch64Linux bytes.length (readLEFrom bytes.get),
      callSiteWith bytes.length bytes.get with
  | some cert, .ok h, some (body, ret) =>
    check bytes cert && provisioned aarch64Linux bytes cert referenceLaunch &&
      reachIn h bytes.get cert.window body ret
  | _, _, _ => false

/-- `reachCheck` with the certificate the bytes determine, accepted and provisioned: the reach run
from the call site (so the kernel evaluates the run with the certificate as a literal). -/
theorem reachCheck_eq {bytes : LEBytes} {cert : Certificate} (derived : certificateOf bytes = some cert)
    (ok : check bytes cert = true) (prov : provisioned aarch64Linux bytes cert referenceLaunch = true) :
    reachCheck bytes = match parseWith aarch64Linux bytes.length (readLEFrom bytes.get),
        callSiteWith bytes.length bytes.get with
      | .ok h, some (body, ret) => reachIn h bytes.get cert.window body ret
      | _, _ => false := by
  unfold reachCheck
  rw [derived]
  split <;> simp_all

/-- The checker's acceptance under the 4 KiB profile, on the headers the reader parses. -/
theorem checkWith_of_check {bytes : LEBytes} {cert : Certificate} (ok : check bytes cert = true)
    {h : Headers} (hparse : parseWith aarch64Linux bytes.length (readLEFrom bytes.get) = .ok h) :
    Arm64Check.checkWith aarch64Linux h bytes.get cert = true := by
  have hc := List.all_eq_true.mp ok aarch64Linux List.mem_cons_self
  rw [hparse] at hc
  exact hc

/-- The process's entry state under an environment on the 4 KiB profile is the vendored entry state
of its launch on the bytes, for bytes the reader parses (`Arm64ProcessLink.initial_eq`). -/
theorem entry_eq {bytes : LEBytes} {file : ByteArray} (agree : ∀ i, file.data[i]? = bytes.get i)
    {h : Headers} (hparse : parseWith aarch64Linux bytes.length (readLEFrom bytes.get) = .ok h)
    {l : LinuxEntry.Launch} {vdso : BitVec 64 → BitVec 8} {ready : Bool} :
    Arm64Process.initialState file ⟨aarch64Linux, l, vdso, ready⟩ =
      Arm64Svc.ofEntry (LinuxEntry.entryState .aarch64 aarch64Linux h bytes.get l) vdso := by
  have hfile : parseWith aarch64Linux file.size (Elf64.readLE file) = .ok h := by
    rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
  rw [Arm64ProcessLink.initial_eq hfile, funext agree]

/-- **The reach check is sound**: the image has a call site, and under the registered aarch64-linux
policy a run-ready launch (the reference launch, at the image's stack demand) has an execution that
returns from the image's `concrete_body` into that site. -/
theorem reachCheck_sound {bytes : LEBytes} (accepted : reachCheck bytes = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i) {profile : Profile}
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∃ body ret, callSite file = some (body, ret) ∧
      Reaches (aarch64LinuxPolicy.models views) file body ret := by
  unfold reachCheck at accepted
  split at accepted
  · next cert h body ret derived hparse site =>
    simp only [Bool.and_eq_true] at accepted
    obtain ⟨⟨ok, prov⟩, reached⟩ := accepted
    have hw := checkWith_of_check ok hparse
    simp only [Arm64Check.checkWith, Bool.and_eq_true, decide_eq_true_eq] at hw
    obtain ⟨⟨⟨⟨⟨wf, -⟩, hwin⟩, hseg⟩, -⟩, -⟩ := hw
    have prov' := prov
    unfold provisioned at prov'
    rw [hparse] at prov'
    simp only [Bool.and_eq_true, decide_eq_true_eq] at prov'
    obtain ⟨adm, sprov⟩ := prov'
    have h16 : aarch64Linux.userLimit % 16 = 0 := by decide
    obtain ⟨hS, L⟩ := Arm64Launch.entry_shifted (get := bytes.get)
      (lo := aarch64Linux.userLimit - cert.window) (top := aarch64Linux.userLimit) vdso0 adm wf
      (by have := LinuxEntry.stackRoom_of_provision adm sprov; omega) (by omega) wf.below64
      adm.topBelowLimit h16 hseg
    unfold reachIn at reached
    split at reached
    · next q rest hf =>
      obtain ⟨n, p, q', hr, hret⟩ := follow_return L hf _ hS
      have demand : Arm64Check.stackDemand file = some cert.window :=
        (Arm64Check.stackDemand_of_agree agree).trans
          (Arm64Check.demand_spec.mpr ⟨cert, derived, ok, rfl⟩)
      refine ⟨body, ret, (callSite_of_agree agree).trans site, ⟨aarch64Linux, referenceLaunch, vdso0, true⟩,
        (runReady_iff demand).mpr (ready_of_provisioned agree List.mem_cons_self prov views),
        p, q', ⟨_, (entry_eq agree hparse).symm, ready_steps hr⟩, hret⟩
    · cases reached
  · cases accepted

/-! ## O-IW at the checked image -/

/-- **The O-IW check** of the bytes against a runtime input: the table check and the reach check. -/
def returnCheck (runtimeInput : ByteArray) (bytes : LEBytes) : Bool :=
  tableCheckWith runtimeInput bytes.length bytes.get && reachCheck bytes

/-- **An image the O-IW check accepts is one the final-image checker accepts**, with the certificate
its bytes determine. -/
theorem returnCheck_checked {runtimeInput : ByteArray} {bytes : LEBytes}
    (accepted : returnCheck runtimeInput bytes = true) :
    ∃ cert, certificateOf bytes = some cert ∧ check bytes cert = true := by
  simp only [returnCheck, Bool.and_eq_true] at accepted
  have reach := accepted.2
  unfold reachCheck at reach
  split at reach
  · next cert _ _ _ derived _ _ =>
    simp only [Bool.and_eq_true] at reach
    exact ⟨cert, derived, reach.1.1⟩
  · cases reach

/-- **The O-IW check is sound**: for an output whose runtime input the check accepts the image
against, the image holds the rendered table (`TableLinked`), and has a call site that a run-ready
launch reaches under the registered policy (`Reaches`). -/
theorem returnCheck_sound {profile : Profile} {aarch64 : profile.target = .aarch64Linux}
    {output : LCBInput (Premises.RegistryLCBProfile profile)} {bytes : LEBytes}
    (accepted : returnCheck output.runtimeInput bytes = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i) (views : Models profile aarch64) :
    TableLinked output file ∧ ∃ body ret, callSite file = some (body, ret) ∧
      Reaches (aarch64LinuxPolicy.models views) file body ret := by
  simp only [returnCheck, Bool.and_eq_true] at accepted
  obtain ⟨-, table⟩ := tableCheck_sound accepted.1
  refine ⟨fun diagnostics rendered => ?_, reachCheck_sound accepted.2 agree views⟩
  rw [linkedTable_of_agree agree]
  exact table diagnostics rendered

/-- **O-IW at the checked image.** For every successful registered run on an LCB profile, an image
whose bytes the O-IW check accepts against the output's runtime input (so the final-image checker
accepts it, `returnCheck_checked`) satisfies O-IW at the image under the registered aarch64-linux
policy (`ImageReturnWords`), given that every return from the image's body into its call site
simulates the LCB body (`ReturnsSimulate`). That premise is the obligation of plan steps 4 and 5;
the call site, the table and the reach come from the check. -/
theorem imageReturnWords {profile : Profile} {aarch64 : profile.target = .aarch64Linux}
    (views : Models profile aarch64) (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile profile)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes (Premises.RegistryLCBProfile profile)) route).run
      input = .ok output)
    {bytes : LEBytes} (accepted : returnCheck output.runtimeInput bytes = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i)
    (simulates : ∀ body ret, callSite file = some (body, ret) →
      ReturnsSimulate output input.project file body ret) :
    ImageReturnWords views output file :=
  have ⟨linked, body, ret, site, reaches⟩ := returnCheck_sound accepted agree views
  returnWords_of_simulation views route ran linked site ⟨reaches, simulates body ret site⟩

end Concrete.NativeImage.ReturnCheck
