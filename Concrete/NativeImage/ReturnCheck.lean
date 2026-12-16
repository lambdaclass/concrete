import Concrete.NativeImage.ImageReplay
import Concrete.NativeImage.Arm64Confine
import Concrete.NativeImage.RuntimeTable

/-!
# O-IW at the checked image (R-0754, milestone 3, part A)

The checks of an image's exact bytes, against the output of a registered run, that give O-IW at the
image (`Arm64Claim.ImageReturnWords`) together with the replay check (`ImageReplay.replayCheck`). Each
is sufficient, not necessary: an image that satisfies O-IW may still be refused (for instance, one
whose reference run needs more than `demandFuel` steps).

- **the table** (`tableCheckWith`, plan step 2): the image has a call site (`Arm64Claim.callSite`) and a
  linked table (`Arm64Claim.linkedTable`), each of its lines is UTF-8 text (`lineText`), and the
  runtime input is those lines' rendering (`Backend.Runtime.qbeDiagnostics`). Since the rendering is
  injective (`RuntimeTable.runtimeInput_injective`), every table whose rendering is the runtime input
  is the linked one (`Arm64Claim.TableLinked`, `tableCheck_sound`).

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

**The reach** (plan step 3) needs no check of its own. `returnsCheck_reaches`: when the returns check
accepts the bytes and the reference launch (`ImageReplay.referenceLaunch`) provisions the certificate's
window, which the replay check requires (`ImageReplay.replayCheck_provisioned`), that launch is
run-ready at the image's stack demand and its own execution returns from the body into the site
(`Arm64Claim.Reaches` under the registered policy). `follow_reach` follows the returns run from the
launch's entry state: a related execution leaves that run only at a store its memory refuses, an
exception, which the checker's claim excludes for a provisioned launch (`live_of_runs`).

**The body run** (plan step 5, route (a)). `bodyWord f` runs the LCB body `f` (`Source.step`) from
its initial state with no arguments for at most `bodyFuel` steps, and gives the value of the word it
returns. `bodyWord_sound`: that word is returned at a state the LCB execution reaches
(`LCBInput.Execution`). `simulateCheck body bytes` accepts when the returns check accepts the bytes
with a word `w` and `bodyWord body = some w`; `simulateCheck_sound` gives `ReturnsSimulate` from
step 4 (`returnsCheck_sound`) and `bodyWord_sound`.

`imageReturnWords`: for every successful registered run on an LCB profile, an image whose bytes
`tableCheckWith` accepts against the output's runtime input and `simulateCheck` accepts against the
output's body, and whose window the reference launch provisions, satisfies O-IW at the image under the
registered policy.

**The route** (plan step 6). `wordsCheck output bytes` is the two checks together. The image-validated
receipt's producer (`Receipt.issue`) runs it on the image a traced build links against the output of
the selection's registered run, on either route, and with the replay check it runs after them supplies
what `imageReturnWords` takes (`Receipt.issue_returnWords`). `wordsCheck_of_agree`:
the checks read the bytes only through their length and reader.
-/

namespace Concrete.NativeImage.ReturnCheck

open Arm64
open Concrete.ImageTheorem
open Concrete.Interfaces (LCBInput Route Registry)
open Concrete.NativeImage.Elf64 (LEBytes Headers parseWith readLEFrom aarch64Linux arm64Profiles)
open Concrete.NativeImage.LinuxEntry (StackProvision)
open Concrete.NativeImage.Arm64Run (ReadyRun)
open Concrete.NativeImage.Arm64Launch (imgAt)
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

/-! ## The checked image's headers and entry state -/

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

/-! ## Every return is the reference run's (plan step 4)

The returns run starts from the lazy reference (`Arm64AnyLaunch.lazyState`), which every admissible
launch is related to, provisioned or not (`Arm64AnyLaunch.Loose`, `Arm64AnyLaunch.entry_loose`). -/

section Returns

open Concrete.NativeImage.Arm64AnyLaunch (Loose Fits looseOk looseOk_svc lazyState step_loose entry_loose)
open Concrete.NativeImage.Arm64Svc (Step)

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
            · rcases step_loose F hS hok ht1 with ⟨s', hs', hS'⟩ | ⟨⟨_, hstop1⟩, -⟩
              · rw [huniq s' hs'] at hS'
                exact .inr ⟨t1, hS', hr⟩
              · exact absurd (steps_stopped (by rw [hstop1]; nofun) hr ▸ hrun) (by rw [hstop1]; nofun)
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
                · rcases step_loose F hS hok ht1 with ⟨s', hs', hS'⟩ | ⟨⟨_, hstop1⟩, -⟩
                  · rw [huniq s' hs'] at hS'
                    exact follow_cover F outside h t1 hS' u v hr ⟨hstepUV, hrun, hlo, hhi, hpc⟩
                  · exact absurd (steps_stopped (by rw [hstop1]; nofun) hr ▸ hrun) (by rw [hstop1]; nofun)
              · cases h
            · cases h
        · cases hstop
    · cases h

/-- **A live state**: every execution under the launch premise from it meets no exception, and its
running states have a step under the premise. -/
def Live (page : Nat) (t : State) : Prop :=
  ∀ n u, ReadyRun page n t u → (∀ msg, u.status ≠ .Exception msg) ∧
    (u.status = .Running → ∃ v, Step page u v ∧ Arm64Run.StderrReady page u v)

theorem Live.step {t u : State} (live : Live page t) (h : Step page t u) (ready : Arm64Run.StderrReady page t u) :
    Live page u := fun n v run => live (n + 1) v (.head h ready run)

/-- A state related to one the returns run covers, running and live, has a step under the launch
premise to a state related to the run's next one. -/
theorem live_step (F : Fits img lo top d) {s s' t : State} (hS : Loose img lo top d s t)
    (run : s.status = .Running) (hok : looseOk img lo top s = true)
    (hn : Arm64Run.next page .full s = some s') (live : Live page t) :
    ∃ t', Step page t t' ∧ Arm64Run.StderrReady page t t' ∧ Loose img lo top d s' t' := by
  obtain ⟨t', ht, ready⟩ := (live 0 t (.refl _)).2 (hS.status.trans run)
  obtain ⟨-, -, unique⟩ := Arm64Run.det_step (detAt_of_looseOk run hok) hn
  rcases step_loose F hS hok ht with ⟨s'', hs, hS'⟩ | ⟨⟨msg, fault⟩, -⟩
  · rw [unique s'' hs] at hS'; exact ⟨t', ht, ready, hS'⟩
  · exact absurd fault ((live.step ht ready 0 t' (.refl _)).1 msg)

/-- **The returns run carries to every live related state**: if the lazy reference run followed from
`s` stops at a return from `body` into `ret`, every live state related to `s` has an execution, under
the launch premise, to a return from `body` into `ret`. -/
theorem follow_reach (F : Fits img lo top d) :
    ∀ {fuel : Nat} {s : State} {code : List (Nat × Arm64Launch.Form)} {low steps : Nat} {q : State}
      {rest : List (Nat × Arm64Launch.Form) × Nat × Nat},
      follow page (looseStop page img lo top body ret) fuel s code low steps =
        some (.stopped (some q), rest) →
      ∀ t, Loose img lo top d s t → Live page t →
        ∃ n p v, ReadyRun page n t p ∧ BodyReturn page body ret p v
  | fuel, s, code, low, steps, q, rest, h, t, hS, live => by
    unfold follow at h
    split at h
    · next run =>
      split at h
      · next a hstop =>
        cases h
        unfold looseStop at hstop
        split at hstop
        · next hok =>
          cases hb : bodyReturnAt page body ret s with
          | none => rw [hb] at hstop; cases hstop
          | some q₀ =>
            have hn : Arm64Run.next page .full s = some q₀ := by
              unfold bodyReturnAt at hb
              split at hb
              · split at hb
                · next q' hn' => split at hb <;> cases hb; exact hn'
                · cases hb
              · cases hb
            obtain ⟨-, hrun, hlo, hhi, hpc⟩ := bodyReturn_of hb
            obtain ⟨t', ht, -, hS'⟩ := live_step F hS run hok hn live
            exact ⟨0, t, t', .refl _, ht, hS.status.trans hrun, by rw [hS.pc]; exact hlo,
              by rw [hS.pc]; exact hhi, by rw [hS'.pc]; exact hpc⟩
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
              · next f s' _ hn =>
                obtain ⟨t', ht, ready, hS'⟩ := live_step F hS run hok hn live
                obtain ⟨n, p, v, hr, hret⟩ := follow_reach F h t' hS' (live.step ht ready)
                exact ⟨n + 1, p, v, .head ht ready hr, hret⟩
              · cases h
            · cases h
        · cases hstop
    · cases h

/-- The entry state of a launch the checker's claim covers is live. -/
theorem live_of_runs {bound : Nat} {s : State} {o : Arm64Refine.Expected}
    (runs : Arm64Refine.RunsRefine page bound s o) : Live page s := fun n u run => by
  refine ⟨fun msg fault => ?_, runs.readyProgress n u run⟩
  obtain ⟨c, exited, -⟩ := runs.readyEnds n u run (by rw [fault]; nofun)
  rw [fault] at exited; cases exited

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

/-- A word of the returns run comes from a run on the parsed headers. -/
theorem returnsWordIn_run {bytes : LEBytes} {window w : Nat}
    {body : ElfSymbols.Symbol} {ret : BitVec 64} {p : Elf64.Profile}
    (h : returnsWordIn bytes window body ret p = some w) :
    ∃ hd q, parseWith p bytes.length (readLEFrom bytes.get) = .ok hd ∧
      returnsIn p hd bytes.get window body ret = some q := by
  unfold returnsWordIn at h
  split at h
  · next hd parsed =>
    split at h
    · next q run => exact ⟨hd, q, parsed, run⟩
    · cases h
  · cases h

/-- **The reach** (plan step 3): for an image whose bytes the returns check accepts, whose certificate's
window the reference launch provisions (the replay check's launch condition,
`ImageReplay.replayCheck_provisioned`), the image has a call site, and under the registered
aarch64-linux policy a run-ready launch (the reference launch, at the image's stack demand) has an
execution that returns from the image's `concrete_body` into that site. The reference launch's entry
state is related to the lazy reference, and it is live (`live_of_runs`): the checker's claim excludes
the one way a related execution leaves the returns run, a refused store. So no check of the reach is
needed beyond these two. -/
theorem returnsCheck_reaches {bytes : LEBytes} {w : Nat} (accepted : returnsCheck bytes = some w)
    {cert : Certificate} (derived : certificateOf bytes = some cert)
    (prov : provisioned aarch64Linux bytes cert referenceLaunch = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i) {profile : Profile}
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∃ body ret, callSite file = some (body, ret) ∧
      Reaches (aarch64LinuxPolicy.models views) file body ret := by
  unfold returnsCheck at accepted
  split at accepted
  · next cert' body ret derived' site =>
    cases derived.symm.trans derived'
    split at accepted
    · next hc =>
      rw [Bool.and_eq_true] at hc
      have ok := hc.1
      have word : ∃ w', returnsWordIn bytes cert.window body ret aarch64Linux = some w' := by
        delta arm64Profiles at accepted
        simp only [List.map_cons] at accepted
        split at accepted
        · next w' rest hmap => exact ⟨w', (List.cons.inj hmap).1⟩
        · cases accepted
      obtain ⟨w', word⟩ := word
      obtain ⟨h, q, hparse, run⟩ := returnsWordIn_run word
      obtain ⟨h', hparse', runs⟩ := Arm64Check.check_sound bytes cert ok aarch64Linux List.mem_cons_self
      cases Except.ok.inj (hparse.symm.trans hparse')
      have hw := checkWith_of_check ok hparse
      simp only [Arm64Check.checkWith, Bool.and_eq_true, decide_eq_true_eq] at hw
      obtain ⟨⟨⟨⟨⟨wf, -⟩, -⟩, hseg⟩, -⟩, -⟩ := hw
      have prov' := prov
      unfold provisioned at prov'
      rw [hparse] at prov'
      simp only [Bool.and_eq_true, decide_eq_true_eq] at prov'
      obtain ⟨adm, sprov⟩ := prov'
      obtain ⟨hS, F⟩ := Arm64AnyLaunch.entry_loose (get := bytes.get) (lo := aarch64Linux.userLimit - cert.window)
        vdso0 adm wf wf.below64 adm.topBelowLimit (by decide) hseg
      unfold returnsIn at run
      split at run
      · next hf =>
        obtain ⟨n, p, v, hr, hret⟩ := follow_reach F hf _ hS (live_of_runs (runs referenceLaunch vdso0 adm sprov))
        have demand : Arm64Check.stackDemand file = some cert.window :=
          (Arm64Check.stackDemand_of_agree agree).trans
            (Arm64Check.demand_spec.mpr ⟨cert, derived, ok, rfl⟩)
        exact ⟨body, ret, (callSite_of_agree agree).trans site, ⟨aarch64Linux, referenceLaunch, vdso0, true⟩,
          (runReady_iff demand).mpr (ready_of_provisioned agree List.mem_cons_self prov views),
          p, v, ⟨_, (entry_eq (env := (⟨aarch64Linux, referenceLaunch, vdso0, true⟩ : Arm64Process.Env)) agree hparse).symm,
            ready_steps hr⟩, hret⟩
      · cases run
    · cases accepted
  · cases accepted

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

/-! ## O-IW at the checked image -/

/-- **O-IW at the checked image.** For every successful registered run on an LCB profile, an image
whose bytes the table check accepts against the output's runtime input and the simulation check
accepts against the output's body (so the final-image checker accepts it, `returnsCheck_sound`), and
whose certificate's window the reference launch provisions, satisfies O-IW at the image under the
registered aarch64-linux policy (`ImageReturnWords`): the table comes from the table check
(`tableCheck_sound`), the call site and the reach from the returns check and the launch
(`returnsCheck_reaches`), and every return's simulation of the LCB body from the simulation check
(`simulateCheck_sound`). The image-validated receipt's producer supplies the three for the image of
every build it gives a receipt (`Receipt.issue_returnWords`). -/
theorem imageReturnWords {profile : Profile} {aarch64 : profile.target = .aarch64Linux}
    (views : Models profile aarch64) (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile profile)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes (Premises.RegistryLCBProfile profile)) route).run
      input = .ok output)
    {bytes : LEBytes} (table : tableCheckWith output.runtimeInput bytes.length bytes.get = true)
    (simulated : simulateCheck output.body bytes = true) {cert : Certificate}
    (derived : certificateOf bytes = some cert)
    (launch : provisioned aarch64Linux bytes cert referenceLaunch = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i) : ImageReturnWords views output file := by
  obtain ⟨w, returns⟩ : ∃ w, returnsCheck bytes = some w := by
    unfold simulateCheck at simulated
    split at simulated
    · next w returns => exact ⟨w, returns⟩
    · cases simulated
  obtain ⟨body, ret, site, reaches⟩ := returnsCheck_reaches returns derived launch agree views
  refine returnWords_of_simulation views route ran (fun diagnostics rendered => ?_) site
    ⟨reaches, simulateCheck_sound simulated agree body ret site⟩
  rw [linkedTable_of_agree agree]
  exact (tableCheck_sound table).2 diagnostics rendered

/-! ## The route's O-IW checks (plan step 6) -/

/-- **The O-IW checks of an image against a registered output**: the table check against the output's
runtime input and the simulation check against its body. The image-validated receipt's producer runs
them on the image a traced build links (`Receipt.issue`). -/
def wordsCheck {p : Interfaces.Profile} (output : LCBInput p) (bytes : LEBytes) : Bool :=
  tableCheckWith output.runtimeInput bytes.length bytes.get && simulateCheck output.body bytes

/-- The O-IW checks read the bytes only through their length and reader, so they agree on the
image of a file and on any bytes the file agrees with. -/
theorem wordsCheck_of_agree {p : Interfaces.Profile} {output : LCBInput p} {file : ByteArray}
    {bytes : LEBytes} (agree : ∀ i, file.data[i]? = bytes.get i) :
    wordsCheck output (LEBytes.ofByteArray file) = wordsCheck output bytes := by
  obtain ⟨hlen, hget⟩ := ImageReplay.ofByteArray_of_agree agree
  have hc := ImageReplay.certificateOf_of_agree agree
  unfold wordsCheck simulateCheck returnsCheck returnsWordIn check
  rw [hc, hlen, hget]

end Concrete.NativeImage.ReturnCheck

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.ReturnCheck.wordsCheck.eq_1
