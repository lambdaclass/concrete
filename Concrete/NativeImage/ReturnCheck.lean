import Concrete.NativeImage.ImageReplay
import Concrete.NativeImage.Arm64Confine
import Concrete.NativeImage.RuntimeTable

/-!
# O-IW at the checked image (R-0754, milestone 3, part A)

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

**Every return is the reference run's** (plan step 4). `returnsCheck bytes` is `some w` when the
final-image checker accepts the certificate the bytes determine, the image's return site lies outside
its body (`retOutside`), and, under every arm64 profile, the returns run (`returnsIn`: from the lazy
reference state `Arm64AnyLaunch.lazyState` with the certificate's window, every state up to the first
return from the body into the site checked by `Arm64AnyLaunch.looseOk`, at most `demandFuel` steps)
returns the word `w`, and the confinement check (`Arm64Confine.confineCheck`, part c) accepts the
state that return reaches. `follow_cover` carries the run to every state related to the lazy
reference (`Arm64AnyLaunch.Loose`): at a return from the body into the site, the word is the run's
(part b), or the execution passed through a state related to the run's return state, from which no
execution reaches the body again (`Arm64Confine.confineCheck_sound`, with the code the run keeps,
`follow_code`). `returnsCheck_sound`: for every launch Linux admits for the image
(`Arm64Process.Admitted`, provisioned or not), every such return in every execution from its entry
returns `w`, with no further premise. The check does not decide these properties: an image that has
them may be refused (a load, whose value is unused, of a window byte no earlier step of the run
stored; a run longer than `demandFuel`; a `ret` after the return through a link register the
confinement check does not know).

**The body run** (plan step 5, route (a)). `bodyWord f` runs the LCB body `f` (`Source.step`) from
its initial state with no arguments for at most `bodyFuel` steps, and gives the value of the word it
returns. `bodyWord_sound`: that word is returned at a state the LCB execution reaches
(`LCBInput.Execution`). `simulateCheck body bytes` accepts when the returns check accepts the bytes
with a word `w` and `bodyWord body = some w`; `simulateCheck_sound` gives `ReturnsSimulate` from
step 4 (`returnsCheck_sound`) and `bodyWord_sound`.

`imageReturnWords`: for every successful registered run on an LCB profile, an image whose bytes
`returnCheck` accepts against the output's runtime input and `simulateCheck` accepts against the
output's body satisfies O-IW at the image under the registered policy.

**The route** (plan step 6). `wordsCheck output bytes` is the two checks together. The image-validated
receipt checker (`Receipt.checkReceipt`) runs it on the image a traced build links against the output
of the input's registered checked run, and its soundness (`Receipt.checkReceipt_sound`) supplies the
two acceptances `imageReturnWords` takes (`Receipt.checkReceipt_returnWords`). `wordsCheck_of_agree`:
the checks read the bytes only through their length and reader.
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

/-- The process's entry state under an environment is the vendored entry state of its launch on the
bytes, for bytes the reader parses under the environment's profile (`Arm64ProcessLink.initial_eq`). -/
theorem entry_eq {bytes : LEBytes} {file : ByteArray} (agree : ∀ i, file.data[i]? = bytes.get i)
    {env : Arm64Process.Env} {h : Headers} (hparse : parseWith env.profile bytes.length (readLEFrom bytes.get) = .ok h) :
    Arm64Process.initialState file env =
      Arm64Svc.ofEntry (LinuxEntry.entryState .aarch64 env.profile h bytes.get env.launch) env.vdso := by
  have hfile : parseWith env.profile file.size (Elf64.readLE file) = .ok h := by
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
        p, q', ⟨_, (entry_eq (env := (⟨aarch64Linux, referenceLaunch, vdso0, true⟩ : Arm64Process.Env)) agree hparse).symm,
          ready_steps hr⟩, hret⟩
    · cases reached
  · cases accepted

/-! ## Every return is the reference run's (plan step 4)

The reach run above starts from `Arm64Launch.refState`, which every launch that provisions the window
is related to (`Arm64Launch.Shifted`). The returns run starts from the lazy reference
(`Arm64AnyLaunch.lazyState`), which every admissible launch is related to, provisioned or not
(`Arm64AnyLaunch.Loose`, `Arm64AnyLaunch.entry_loose`). -/

section Returns

open Concrete.NativeImage.Arm64AnyLaunch (Loose Fits looseOk looseOk_svc lazyState step_loose entry_loose)

variable {page : Nat} {img : BitVec 64 → Bool} {lo top d : Nat} {body : ElfSymbols.Symbol}
  {ret : BitVec 64}

/-- **The stop test of the returns run**: refuse (`some none`) a state the relation does not cover
(`Arm64AnyLaunch.looseOk`), stop at a return from `body` into `ret` (`bodyReturnAt`), continue
otherwise. -/
def looseStop (page : Nat) (img : BitVec 64 → Bool) (lo top : Nat) (body : ElfSymbols.Symbol)
    (ret : BitVec 64) (_ : Nat) (s : State) : Option (Option State) :=
  if looseOk img lo top s then (bodyReturnAt page body ret s).map some else some none

/-- The return site lies outside the body's extent. -/
def retOutside (body : ElfSymbols.Symbol) (ret : BitVec 64) : Bool :=
  !decide (body.value ≤ ret.toNat ∧ ret.toNat < body.value + body.size)

/-- A running state the relation covers makes no `write`, so its step is the executor's. -/
theorem detAt_of_looseOk {s : State} (run : s.status = .Running) (hok : looseOk img lo top s = true) :
    Arm64Run.detAt s = true := by
  unfold Arm64Run.detAt
  rw [Bool.and_eq_true, decide_eq_true_eq]
  refine ⟨run, ?_⟩
  split
  · rfl
  · next w hf =>
    split
    · next hc =>
      split
      · next fd buf count hw => exact absurd hw (looseOk_svc hok hf hc.1 hc.2 fd buf count)
      · rfl
    · rfl

/-- A stopped state reaches only itself. -/
theorem steps_stopped {u v : State} (hs : u.status ≠ .Running) (h : Arm64Run.Steps page u v) : v = u := by
  rcases Arm64Refine.Steps.cases_head h with rfl | ⟨w, hw, -⟩
  · rfl
  · exact absurd hw (Arm64Run.not_step_of_stopped hs)

/-- **The returns run covers every related state**: if the lazy reference run followed from `s`
stops at a return from `body` into `ret` reaching `q`, then at every return from `body` into `ret`
of every execution from a state related to `s`, the returned word is `q`'s, unless the execution
passed through a state related to `q` (after the reference run's return). -/
theorem follow_cover (F : Fits img lo top d) (outside : retOutside body ret = true) :
    ∀ {fuel : Nat} {s : State} {code : List (Nat × Arm64Launch.Form)} {low steps : Nat} {q : State}
      {rest : List (Nat × Arm64Launch.Form) × Nat × Nat},
      follow page (looseStop page img lo top body ret) fuel s code low steps =
        some (.stopped (some q), rest) →
      ∀ t, Loose img lo top d s t → ∀ u v, Arm64Run.Steps page t u → BodyReturn page body ret u v →
        returnWord v = returnWord q ∨ ∃ t', Loose img lo top d q t' ∧ Arm64Run.Steps page t' u
  | fuel, s, code, low, steps, q, rest, h, t, hS, u, v, hu, hb => by
    have notIn : ∀ x : State, x.pc = ret → ¬(body.value ≤ x.pc.toNat ∧ x.pc.toNat < body.value + body.size) := by
      intro x hx hin
      rw [hx] at hin
      simp only [retOutside, Bool.not_eq_true', decide_eq_false_iff_not] at outside
      exact outside hin
    obtain ⟨hstepUV, hrun, hlo, hhi, hpc⟩ := hb
    unfold follow at h
    split at h
    · next run =>
      split at h
      · next a hstop =>
        cases h
        unfold looseStop at hstop
        split at hstop
        · next hok =>
          cases hbr : bodyReturnAt page body ret s with
          | none => rw [hbr] at hstop; cases hstop
          | some q₀ =>
            rw [hbr] at hstop
            cases hstop
            have hn : Arm64Run.next page .full s = some q := by
              unfold bodyReturnAt at hbr
              split at hbr
              · split at hbr
                · next q' hn' => split at hbr <;> cases hbr; exact hn'
                · cases hbr
              · cases hbr
            obtain ⟨-, -, huniq⟩ := Arm64Run.det_step (detAt_of_looseOk run hok) hn
            rcases Arm64Refine.Steps.cases_head hu with rfl | ⟨t1, ht1, hr⟩
            · rcases step_loose F hS hok hstepUV with ⟨s', hs', hS'⟩ | ⟨-, hpc'⟩
              · rw [huniq s' hs'] at hS'
                exact .inl (by unfold returnWord; rw [show Reg.x0 = Reg.gpr 0#5 from rfl, hS'.gpr])
              · exact absurd ⟨hlo, hhi⟩ (notIn u (hpc' ▸ hpc))
            · rcases step_loose F hS hok ht1 with ⟨s', hs', hS'⟩ | ⟨hstop1, -⟩
              · rw [huniq s' hs'] at hS'
                exact .inr ⟨t1, hS', hr⟩
              · exact absurd (steps_stopped hstop1 hr ▸ hrun) hstop1
        · cases hstop
      · next hstop =>
        unfold looseStop at hstop
        split at hstop
        · next hok =>
          have hbr : bodyReturnAt page body ret s = none := by
            cases hb' : bodyReturnAt page body ret s
            · rfl
            · rw [hb'] at hstop; cases hstop
          match fuel, h with
          | fuel + 1, h =>
            simp only at h
            split at h
            · next hdet =>
              split at h
              · next f s1 _ hn =>
                obtain ⟨-, -, huniq⟩ := Arm64Run.det_step hdet hn
                rcases Arm64Refine.Steps.cases_head hu with rfl | ⟨t1, ht1, hr⟩
                · exfalso
                  rcases step_loose F hS hok hstepUV with ⟨s', hs', hS'⟩ | ⟨-, hpc'⟩
                  · rw [huniq s' hs'] at hS'
                    have hs1 : s1.pc = ret := by rw [← hS'.pc]; exact hpc
                    rw [hS.status] at hrun
                    rw [hS.pc] at hlo hhi
                    have : bodyReturnAt page body ret s = some s1 := by
                      simp only [bodyReturnAt, hrun, hlo, hhi, and_self, ↓reduceIte, hn, hs1]
                    rw [hbr] at this; cases this
                  · exact notIn u (hpc' ▸ hpc) ⟨hlo, hhi⟩
                · rcases step_loose F hS hok ht1 with ⟨s', hs', hS'⟩ | ⟨hstop1, -⟩
                  · rw [huniq s' hs'] at hS'
                    exact follow_cover F outside h t1 hS' u v hr ⟨hstepUV, hrun, hlo, hhi, hpc⟩
                  · exact absurd (steps_stopped hstop1 hr ▸ hrun) hstop1
              · cases h
            · cases h
        · cases hstop
    · cases h

/-- **The returns run keeps the code**: the state the run's return reaches has the executable words
of the state it starts from (`Arm64Confine.code_step`). -/
theorem follow_code :
    ∀ {fuel : Nat} {s : State} {code : List (Nat × Arm64Launch.Form)} {low steps : Nat} {q : State}
      {rest : List (Nat × Arm64Launch.Form) × Nat × Nat},
      follow page (looseStop page img lo top body ret) fuel s code low steps =
        some (.stopped (some q), rest) →
      ∀ a, Arm64Sym.codeWord q.mem a = Arm64Sym.codeWord s.mem a
  | fuel, s, code, low, steps, q, rest, h, a => by
    unfold follow at h
    split at h
    · next run =>
      split at h
      · next _ hstop =>
        cases h
        unfold looseStop at hstop
        split at hstop
        · next hok =>
          cases hbr : bodyReturnAt page body ret s with
          | none => rw [hbr] at hstop; cases hstop
          | some q₀ =>
            rw [hbr] at hstop
            cases hstop
            exact Arm64Confine.code_step hok (bodyReturn_of hbr).1 a
        · cases hstop
      · next hstop =>
        unfold looseStop at hstop
        split at hstop
        · next hok =>
          match fuel, h with
          | fuel + 1, h =>
            simp only at h
            split at h
            · next hdet =>
              split at h
              · next f s1 _ hn =>
                obtain ⟨hstep, -, -⟩ := Arm64Run.det_step hdet hn
                rw [follow_code h a, Arm64Confine.code_step hok hstep a]
              · cases h
            · cases h
        · cases hstop
    · cases h

end Returns

/-- **The returns run** under the profile `p` on the parsed headers `h` of the bytes `get`, with the
window `window`: the lazy reference run (`Arm64AnyLaunch.lazyState`, `window` bytes below `userLimit`)
followed (at most `demandFuel` steps) to a return from `body` into `ret`, with every state up to it
covered (`looseStop`); the state that return reaches. -/
def returnsIn (p : Elf64.Profile) (h : Headers) (get : Nat → Option UInt8) (window : Nat)
    (body : ElfSymbols.Symbol) (ret : BitVec 64) : Option State :=
  match follow p.pageSize
      (looseStop p.pageSize (imgAt p h) (p.userLimit - window) p.userLimit body ret) demandFuel
      (Arm64AnyLaunch.lazyState p h get (p.userLimit - window) p.userLimit) [] p.userLimit 0 with
  | some (.stopped (some q), _) => some q
  | _ => none

/-- The word the returns run under `p` returns, for the bytes, when the confinement check
(`Arm64Confine.confineCheck`) accepts the state that return reaches. -/
def returnsWordIn (bytes : LEBytes) (window : Nat) (body : ElfSymbols.Symbol) (ret : BitVec 64)
    (p : Elf64.Profile) : Option Nat :=
  match parseWith p bytes.length (readLEFrom bytes.get) with
  | .ok h =>
    match returnsIn p h bytes.get window body ret with
    | some q =>
      if Arm64Confine.confineCheck (Arm64AnyLaunch.lazyState p h bytes.get (p.userLimit - window) p.userLimit).mem
          (p.userLimit - window) p.userLimit body q then some (returnWord q)
      else none
    | none => none
  | .error _ => none

/-- **The returns check**: the checker accepts the certificate the bytes determine, the image has a
call site whose return site lies outside its body (`retOutside`), and under every arm64 profile the
returns run with the certificate's window returns the same word; that word. -/
def returnsCheck (bytes : LEBytes) : Option Nat :=
  match certificateOf bytes, callSiteWith bytes.length bytes.get with
  | some cert, some (body, ret) =>
    if check bytes cert && retOutside body ret then
      match arm64Profiles.map (returnsWordIn bytes cert.window body ret) with
      | some w :: rest => if rest.all (· == some w) then some w else none
      | _ => none
    else none
  | _, _ => none

/-- `returnsCheck` with the certificate the bytes determine, accepted: the runs from the call site
(so the kernel evaluates them with the certificate as a literal). -/
theorem returnsCheck_eq {bytes : LEBytes} {cert : Certificate} (derived : certificateOf bytes = some cert)
    (ok : check bytes cert = true) :
    returnsCheck bytes = match callSiteWith bytes.length bytes.get with
      | some (body, ret) =>
        if retOutside body ret then
          match arm64Profiles.map (returnsWordIn bytes cert.window body ret) with
          | some w :: rest => if rest.all (· == some w) then some w else none
          | _ => none
        else none
      | none => none := by
  unfold returnsCheck
  rw [derived]
  cases callSiteWith bytes.length bytes.get with
  | none => rfl
  | some site => simp only [ok, Bool.true_and]

/-- **The returns check is sound**: for an image whose bytes it accepts with the word `w`, the
checker accepts the certificate its bytes determine, the image has a call site, and every return
from the body into the site, of every execution from the entry of every launch Linux admits for the
image (`Arm64Process.Admitted`: provisioned or not, any vDSO bytes, stderr ready or not), returns
`w`. -/
theorem returnsCheck_sound {bytes : LEBytes} {w : Nat} (accepted : returnsCheck bytes = some w)
    {file : ByteArray} (agree : ∀ i, file.data[i]? = bytes.get i) :
    ∃ cert body ret, certificateOf bytes = some cert ∧ check bytes cert = true ∧
      callSite file = some (body, ret) ∧
      ∀ env : Arm64Process.Env, Arm64Process.Admitted file env → ∀ p q,
        Arm64Run.Steps env.profile.pageSize (Arm64Process.initialState file env) p →
        BodyReturn env.profile.pageSize body ret p q → returnWord q = w := by
  unfold returnsCheck at accepted
  split at accepted
  · next cert body ret derived site =>
    split at accepted
    · next hc =>
      rw [Bool.and_eq_true] at hc
      obtain ⟨ok, outside⟩ := hc
      -- every profile's returns run returns `w`
      have words : ∀ p ∈ arm64Profiles, returnsWordIn bytes cert.window body ret p = some w := by
        split at accepted
        · next w' rest hmap =>
          split at accepted
          · next hall =>
            cases accepted
            intro p hp
            have hm : returnsWordIn bytes cert.window body ret p ∈
                arm64Profiles.map (returnsWordIn bytes cert.window body ret) := List.mem_map_of_mem hp
            rw [hmap] at hm
            rcases List.mem_cons.mp hm with e | e
            · exact e
            · exact beq_iff_eq.mp (List.all_eq_true.mp hall _ e)
          · cases accepted
        · cases accepted
      refine ⟨cert, body, ret, derived, ok, (callSite_of_agree agree).trans site,
        fun env admitted p' q' reached returns => ?_⟩
      obtain ⟨hp, adm⟩ := admitted
      have hc := List.all_eq_true.mp ok env.profile hp
      split at hc
      · next h hparse =>
        have hfile : parseWith env.profile file.size (Elf64.readLE file) = .ok h := by
          rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
        rw [Arm64ProcessLink.launchHeaders_eq hfile, Arm64ProcessLink.admissible_iff] at adm
        simp only [Arm64Check.checkWith, Bool.and_eq_true, decide_eq_true_eq] at hc
        obtain ⟨⟨⟨⟨⟨wf, -⟩, hwin⟩, hseg⟩, -⟩, -⟩ := hc
        have h16 : env.profile.userLimit % 16 = 0 := by
          have := wf.limitAligned
          rcases wf.pageSize with e | e | e <;> rw [e] at this <;> omega
        have hw := words env.profile hp
        simp only [returnsWordIn, hparse] at hw
        cases hr : returnsIn env.profile h bytes.get cert.window body ret with
        | none => simp [hr] at hw
        | some q =>
          simp only [hr] at hw
          split at hw
          case isFalse => cases hw
          rename_i confine
          simp only [Option.some.injEq] at hw
          subst hw
          unfold returnsIn at hr
          split at hr
          · next rest hf =>
            cases hr
            obtain ⟨hS, F⟩ := Arm64AnyLaunch.entry_loose (get := bytes.get) (lo := env.profile.userLimit - cert.window)
              env.vdso adm wf wf.below64 adm.topBelowLimit h16 hseg
            rw [entry_eq agree hparse] at reached
            rcases follow_cover F outside hf _ hS p' q' reached returns with e | ⟨t', hS', hr'⟩
            · exact e
            · obtain ⟨-, run, hlo, hhi, -⟩ := returns
              exact absurd ⟨hlo, hhi⟩ (Arm64Confine.confineCheck_sound confine (follow_code hf) hS' hr' run)
          · cases hr
      · cases hc
    · cases accepted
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

/-! ## The body run (plan step 5, route (a)) -/

section BodyRun

open LeanCompilerBackend.Verified

/-- **The LCB body's run**, at most `fuel` steps of `Source.step` from `s`: the state at which the
body returns and the value it returns. -/
def bodyRun (f : Source.Function) : Nat → Source.State → Option (Source.State × Source.Value)
  | 0, _ => none
  | n + 1, s =>
    match Source.step f s with
    | .ok (.returned v) => some (s, v)
    | .ok (.next t) => bodyRun f n t
    | .error _ => none

/-- The steps `bodyRun` allows. -/
def bodyFuel : Nat := 100000

/-- The word the LCB body returns from its initial state with no arguments (the slice 0 body
takes none), within `bodyFuel` steps. -/
def bodyWord (f : Source.Function) : Option Nat :=
  match Source.initial f #[] with
  | .ok s =>
    match bodyRun f bodyFuel s with
    | some (_, .word w) => some w.toNat
    | _ => none
  | .error _ => none

theorem bodyRun_sound {f : Source.Function} :
    ∀ {n : Nat} {s t : Source.State} {v : Source.Value}, bodyRun f n s = some (t, v) →
      ConcreteSpec.Transition.Steps (fun q q' => ∃ s t, q = some s ∧ q' = some t ∧ Source.Step f s t)
          (some s) (some t) ∧
        Source.step f t = .ok (.returned v)
  | 0, _, _, _, h => by cases h
  | n + 1, s, t, v, h => by
    unfold bodyRun at h
    split at h
    · next v' e =>
      cases h
      exact ⟨.nil _, e⟩
    · next t' e =>
      obtain ⟨hs, ht⟩ := bodyRun_sound h
      exact ⟨.cons ⟨s, t', rfl, rfl, e⟩ hs, ht⟩
    · cases h

/-- **The body word is the LCB body's**: if `bodyWord` gives `w`, a state the LCB execution of
`output` reaches returns a word whose value is `w`. -/
theorem bodyWord_sound {profile : Profile} {output : LCBInput (Premises.RegistryLCBProfile profile)}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {w : Nat} (h : bodyWord output.body = some w) :
    ∃ s word, (LCBInput.Execution
        (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Event
        project).finite output (some s) ∧
      Source.step output.body s = .ok (.returned (.word word)) ∧ word.toNat = w := by
  unfold bodyWord at h
  split at h
  · next s0 e0 =>
    split at h
    · next t word e =>
      cases h
      obtain ⟨steps, ret⟩ := bodyRun_sound e
      refine ⟨t, word, ⟨some s0, ?_, steps⟩, ret, rfl⟩
      show some s0 = (Source.initial output.body #[]).toOption
      rw [e0]; rfl
    · cases h
  · cases h

end BodyRun

/-- **The simulation check**: the returns check accepts the bytes with a word, and the LCB body of
`output` returns that word (`bodyWord`). -/
def simulateCheck (body : LeanCompilerBackend.Verified.Source.Function) (bytes : LEBytes) : Bool :=
  match returnsCheck bytes with
  | some w => bodyWord body == some w
  | none => false

/-- The simulation check accepts bytes the returns check accepts with the word the body returns. -/
theorem simulateCheck_of {body : LeanCompilerBackend.Verified.Source.Function} {bytes : LEBytes} {w : Nat}
    (returns : returnsCheck bytes = some w) (word : bodyWord body = some w) :
    simulateCheck body bytes = true := by
  simp only [simulateCheck, returns, word, beq_self_eq_true]

/-- The simulation check refuses bytes the returns check accepts with a word the body does not
return. -/
theorem simulateCheck_refused {body : LeanCompilerBackend.Verified.Source.Function} {bytes : LEBytes}
    {w w' : Nat} (returns : returnsCheck bytes = some w) (word : bodyWord body = some w') (ne : w' ≠ w) :
    simulateCheck body bytes = false := by
  simp only [simulateCheck, returns, word]
  exact Bool.eq_false_iff.mpr fun e => ne (Option.some.inj (beq_iff_eq.mp e))

/-- The simulation check refuses bytes the returns check refuses. -/
theorem simulateCheck_of_none {body : LeanCompilerBackend.Verified.Source.Function} {bytes : LEBytes}
    (returns : returnsCheck bytes = none) : simulateCheck body bytes = false := by
  simp only [simulateCheck, returns]

/-- **The simulation check is sound**: if it accepts the bytes against `output`'s body, every return
from the image's body into its call site, in every execution of every launch Linux admits for the
image, simulates the LCB body (`ReturnsSimulate`). -/
theorem simulateCheck_sound {profile : Profile} {output : LCBInput (Premises.RegistryLCBProfile profile)}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {bytes : LEBytes}
    (accepted : simulateCheck output.body bytes = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    ∀ body ret, callSite file = some (body, ret) → ReturnsSimulate output project file body ret := by
  intro body ret site
  unfold simulateCheck at accepted
  split at accepted
  · next w returns =>
    obtain ⟨s, word, reached, stepped, same⟩ :=
      bodyWord_sound (project := project) (beq_iff_eq.mp accepted)
    obtain ⟨-, body', ret', -, -, site', words⟩ := returnsCheck_sound returns agree
    rw [site, Option.some.injEq, Prod.mk.injEq] at site'
    obtain ⟨rfl, rfl⟩ := site'
    intro env admitted p q reached' returned
    exact ⟨s, word, reached, stepped, same.trans (words env admitted p q reached' returned).symm⟩
  · cases accepted

/-- **O-IW at the checked image.** For every successful registered run on an LCB profile, an image
whose bytes the O-IW check accepts against the output's runtime input (so the final-image checker
accepts it, `returnCheck_checked`) and the simulation check accepts against the output's body
satisfies O-IW at the image under the registered aarch64-linux policy (`ImageReturnWords`): the call
site, the table and the reach come from the O-IW check, and every return's simulation of the LCB
body from the simulation check (`simulateCheck_sound`). The image-validated receipt checker supplies
both acceptances for the image of every build it accepts (`Receipt.checkReceipt_sound`). -/
theorem imageReturnWords {profile : Profile} {aarch64 : profile.target = .aarch64Linux}
    (views : Models profile aarch64) (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile profile)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes (Premises.RegistryLCBProfile profile)) route).run
      input = .ok output)
    {bytes : LEBytes} (accepted : returnCheck output.runtimeInput bytes = true) {file : ByteArray}
    (simulated : simulateCheck output.body bytes = true) (agree : ∀ i, file.data[i]? = bytes.get i) :
    ImageReturnWords views output file :=
  have ⟨linked, body, ret, site, reaches⟩ := returnCheck_sound accepted agree views
  returnWords_of_simulation views route ran linked site
    ⟨reaches, simulateCheck_sound simulated agree body ret site⟩

/-! ## The route's O-IW checks (plan step 6) -/

/-- **The O-IW checks of an image against a registered output**: the O-IW check against the output's
runtime input and the simulation check against its body. The image-validated receipt checker runs
them on the image a traced build links (`Receipt.checkReceipt`). -/
def wordsCheck {p : Interfaces.Profile} (output : LCBInput p) (bytes : LEBytes) : Bool :=
  returnCheck output.runtimeInput bytes && simulateCheck output.body bytes

/-- The O-IW checks read the bytes only through their length and reader, so they agree on the
image of a file and on any bytes the file agrees with. -/
theorem wordsCheck_of_agree {p : Interfaces.Profile} {output : LCBInput p} {file : ByteArray}
    {bytes : LEBytes} (agree : ∀ i, file.data[i]? = bytes.get i) :
    wordsCheck output (LEBytes.ofByteArray file) = wordsCheck output bytes := by
  obtain ⟨hlen, hget⟩ := ImageReplay.ofByteArray_of_agree agree
  have hc := ImageReplay.certificateOf_of_agree agree
  unfold wordsCheck returnCheck simulateCheck reachCheck returnsCheck returnsWordIn check provisioned
  rw [hc, hlen, hget]

end Concrete.NativeImage.ReturnCheck

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.ReturnCheck.wordsCheck.eq_1
