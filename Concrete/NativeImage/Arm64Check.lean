import Concrete.NativeImage.Arm64Launch
import Concrete.NativeImage.EntryWords

/-!
# The final-image checker for aarch64-linux (R-0754, milestone 2, step 4)

`check : LEBytes → Certificate → Bool` is run by kernel evaluation on an image's exact bytes. For
each of the three arm64 profiles (`arm64Profiles`: 4, 16 and 64 KiB pages) it parses the bytes
with the ELF reader (`Elf64.parseWith`) and checks (`checkWith`):

- the window: at most `LinuxEntry.stackExpand` (128 KiB) bytes, below the profile's `userLimit` and
  above every segment's pages. A larger window is refused: Linux's provisioning never guarantees it
  (`LinuxEntry`, "The stack's provisioning");
- the entry object (`entryObjectAt`): the image's executable words at its entry are a `bl` (the
  linker's `bl main`) followed by the fixed words of `NativeEntry.aarch64Linux`, compared as 32-bit
  words (so a changed `udf #0` is refused like any other changed word);
- the reference run (`walk`): from the reference state (`Arm64Launch.refState`: the entry, the
  stack pointer at `userLimit`, a zero read-write window of `cert.window` bytes below it, the
  segments), at most `cert.bound` steps of the composed executor (`Arm64Run.next` under `.full`)
  while each state is deterministic (`Arm64Run.detAt`). At each running state before its step: the
  fetched word is not a UDF word, its instruction has a covered form whose accesses lie in the
  window (through the stack pointer) or in the image (otherwise) and makes no `write`
  (`Arm64Launch.stepOk`), stdout is empty and stderr a prefix of the expected stderr; and the
  address and form are recorded (`record`): an address met again must have the same form.

The run ends in one of two ways, and the ending must be the certificate's `ending`:
- `.stop`: a stopped state, `Exited c` with `exitStatus c` the expected status, stdout empty and
  stderr exactly the expected bytes;
- `.writeAll be code`: a running state at the entry of `be`'s `write_all` with the call checked, its
  frame in the window and its nonempty buffer in the image (`Arm64Launch.wallOk`), readable, stderr
  followed by the buffer exactly the expected bytes, the `bl` to `write` landing on the entry
  object's `write` and, at the return address, `mov w0, #code; bl _exit` landing on the entry
  object's `_exit`, with `exitStatus code` the expected status; the steps of the loop and the tail
  fit in what is left of `cert.bound`.

At the ending, the recorded rows must equal `cert.code` exactly, so every row of the certificate is
an instruction the reference run executes before its ending, with the form the vendored decoder
reads at that address, once, in the order the run first meets them: an unused, duplicated or
conflicting row, or a missing one, is refused. The instructions of `write_all`, `write` and the
tail after the second ending are not rows: the ending's checks compare them with their fixed
tables (`Arm64WriteAll.writeStub`, `Arm64WriteAll.exitStub` and the backend's body).

`check_sound`: for every profile of `arm64Profiles` the reader accepts the bytes, and for every
admissible launch whose provisioned stack reaches `cert.window` bytes below the stack pointer (the
residual environment premise `LinuxEntry.StackProvision`, catalog id `P_stack_provision`) and every
choice of the vDSO's bytes, the vendored entry state satisfies `Arm64Refine.RunsRefine` with the
certificate's bound and observation. The proof is `LinuxEntry.stackRoom_of_provision` (the stack
mapping holds the window), `Arm64Launch.entry_shifted` (every such launch is related to the
reference state), `walk_sound`
(the checked reference run carries the claim to every related state, through
`Arm64Launch.safe_cover` and `Arm64Launch.ready_cover` at each step and
`Arm64Launch.writeAll_end` at the end), and `Arm64Refine.runsRefine_of`.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.

`check_nodup`: the rows of every certificate `check` accepts have distinct addresses (`record`
extends the rows only by an address it has not met, and the walk ends with the rows equal to
`cert.code`).

`check_entry`: an accepted image holds the entry object at its entry under every profile; with
`stubs_entryWords` those are the words the vendored decoder reads as `_start`, `write`, `_exit`
and `abort`.

`certify` computes a certificate from the image's bytes, the expected observation and the ending,
by following the reference run under the 4 KiB profile; `check` does not trust it.

**The stack demand** (`stackDemand`, `demand`) is an executable function of the bytes alone:
`certificateOf` follows the reference run once (`follow`, the walk `certify` also uses) to the
first ending it reaches and reads its ending and observation there; the demand is that
certificate's window when `check` accepts it, `none` otherwise (`demand_spec`). It is not proved
to be the least window `check` accepts.

**O-IW for a checked image.** `noAbort`: no execution from a checked image's entry, under any
admissible launch with `StackProvision`, reaches a running state whose fetched word is a UDF word, so
none reaches `abort` (`udf #0`) or any other UDF word. This is a fact about the image `check`
accepted, not about the compiler's output in general.
-/

namespace Concrete.NativeImage.Arm64Check

open Arm64
open Concrete.NativeImage.Elf64 (Profile Headers LEBytes parseWith readLEFrom aarch64Linux
  aarch64Linux16k aarch64Linux64k arm64Profiles)
open Concrete.NativeImage.LinuxEntry (Launch Admissible stackPointer entryState StackProvision)
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Refine
open Concrete.NativeImage.Arm64Launch
open Concrete.NativeImage.Arm64WriteAll (Backend writeAllCall tailAt Tail blAt)
open Concrete.NativeImage.Arm64Sym (codeWord decodedAt)

/-- How the checked stretch of the reference run ends. -/
inductive Ending where
  /-- The run stops. -/
  | stop
  /-- The run reaches the entry of `be`'s `write_all`, which returns to `mov w0, #code; bl _exit`. -/
  | writeAll (be : Backend) (code : BitVec 16)
  deriving DecidableEq, Repr

/-- **A per-image certificate.** -/
structure Certificate where
  /-- The expected observation: exit status and stderr bytes (stdout empty). -/
  observation : Expected
  /-- The stack bytes below the entry stack pointer the code may touch. -/
  window : Nat
  /-- The bound on every execution under the launch premise. -/
  bound : Nat
  /-- The instructions the reference run executes before its ending, each once, in first-visit
  order: address and decoded form (`check` requires exactly these). -/
  code : List (Nat × Form)
  ending : Ending
  deriving DecidableEq, Repr

/-! ## The entry object -/

/-- The fixed words of the entry object, in object order (every word but `bl main`). -/
def entryFixed : List Nat := NativeEntry.fixedWords NativeEntry.aarch64Linux

/-- The byte offset of the stub `name` in the entry object (its first word); `bl main` is word 0. -/
def stubOffset (name : String) : Nat :=
  4 * ((NativeEntry.aarch64Linux.takeWhile (·.name != name)).map (·.body.length)).sum

theorem stubOffsets : stubOffset "write" = 16 ∧ stubOffset "_exit" = 28 := by decide

/-- **The entry object at `B`**: a `bl` (the linker's `bl main`), then the entry object's fixed
words at the consecutive executable words, compared as 32-bit words. -/
def entryObjectAt (M : Memory) (B : BitVec 64) : Bool :=
  (blAt M B).isSome &&
    entryFixed.zipIdx.all fun (w, j) =>
      decide (codeWord M (B + BitVec.ofNat 64 (4 * (j + 1))) = some (BitVec.ofNat 32 w))

/-! ## The walk -/

/-- The fetched word, if any, is not a UDF word. -/
def noUdfAt (s : State) : Bool :=
  match fetch s with
  | some w => !udfWord w
  | none => true

/-- The form of the instruction at `s`, if it has one. -/
def formAt (s : State) : Option Form :=
  match fetch s with
  | some w =>
    match Arm64.decode w with
    | some i => classify i
    | none => none
  | none => none

/-- **The rows met so far, with the instruction at address `a` of form `f`**: unchanged if `a` is
a row with form `f`, extended at the end if `a` is not a row, `none` if `a` is a row with another
form. -/
def record (seen : List (Nat × Form)) (a : Nat) (f : Form) : Option (List (Nat × Form)) :=
  match seen.lookup a with
  | some g => if f = g then some seen else none
  | none => some (seen ++ [(a, f)])

/-- Stdout empty and stderr a prefix of the expected bytes. -/
def streamsOk (o : Expected) (s : State) : Bool :=
  s.stdoutBytes.isEmpty && s.stderrBytes.isPrefixOf o.stderrBits

/-- A stopped state with the expected observation. -/
def exitOk (o : Expected) (s : State) : Bool :=
  match s.status with
  | .Exited c => decide (Syscall.exitStatus c.toNat = o.status) && s.stdoutBytes.isEmpty &&
      decide (s.stderrBytes = o.stderrBits)
  | _ => false

/-- The `bl` at `a` lands on the entry object's stub at offset `off` from the entry `E`. -/
def callsStub (M : Memory) (a E : BitVec 64) (off : Nat) : Bool :=
  match blAt M a with
  | some x => decide (a + x = E + BitVec.ofNat 64 off)
  | none => false

/-- **The second ending at `s`, with `b` steps left**, for the entry `E`. The steps the ending takes
are checked against `b` before any byte of the buffer is read, so the work on the buffer is bounded
by the steps left. -/
def writeAllOk (page : Nat) (img : BitVec 64 → Bool) (lo top : Nat) (E : BitVec 64) (o : Expected)
    (be : Backend) (code : BitVec 16) (b : Nat) (s : State) : Bool :=
  writeAllCall be page s && decide (Tail.cost .exit + be.cost (s.readReg64 (.gpr 1#5)).toNat ≤ b) &&
    wallOk img lo top be s &&
    (match readBytes s.mem (s.readReg64 (.gpr 0#5)).toNat (s.readReg64 (.gpr 1#5)).toNat with
     | some bytes => decide (s.stderrBytes ++ bytes.map (·.toBitVec) = o.stderrBits)
     | none => false) &&
    tailAt .exit code s.mem (s.readReg64 (.gpr 0x1e#5)) &&
    decide (Syscall.exitStatus code.toNat = o.status) && s.stdoutBytes.isEmpty &&
    callsStub s.mem (s.pc + BitVec.ofNat 64 be.blOff) E (stubOffset "write") &&
    callsStub s.mem (s.readReg64 (.gpr 0x1e#5) + BitVec.ofNat 64 4) E (stubOffset "_exit")

/-- The certificate's second ending at the running state `s`, with `b` steps left. -/
def endsAt (page : Nat) (img : BitVec 64 → Bool) (lo top : Nat) (E : BitVec 64) (cert : Certificate)
    (b : Nat) (s : State) : Bool :=
  match cert.ending with
  | .stop => false
  | .writeAll be code => writeAllOk page img lo top E cert.observation be code b s

/-- The checks at a running state before its step. -/
def runOk (img : BitVec 64 → Bool) (lo top : Nat) (cert : Certificate) (s : State) : Bool :=
  noUdfAt s && stepOk img lo top s && streamsOk cert.observation s && detAt s

/-- **The reference run, checked**, with `b` steps left and the rows `seen` met so far. -/
def walk (page : Nat) (img : BitVec 64 → Bool) (lo top : Nat) (E : BitVec 64) (cert : Certificate) :
    Nat → List (Nat × Form) → State → Bool
  | b, seen, s =>
    if s.status = .Running then
      (endsAt page img lo top E cert b s && decide (seen = cert.code)) ||
        match b with
        | 0 => false
        | b + 1 =>
          runOk img lo top cert s &&
            match formAt s, next page .full s with
            | some f, some t =>
              match record seen s.pc.toNat f with
              | some seen' => walk page img lo top E cert b seen' t
              | none => false
            | _, _ => false
    else decide (cert.ending = .stop) && exitOk cert.observation s && decide (seen = cert.code)

/-! ## The checker -/

/-- The image's memory: the segments where the reader loads them, nothing elsewhere. -/
def imageMemory (p : Profile) (h : Headers) (get : Nat → Option UInt8) : Memory :=
  entryMemory ⟨h.entry, 0, segCell p h get⟩ fun _ => 0#8

/-- The check under one profile, on the parsed headers. -/
def checkWith (p : Profile) (h : Headers) (get : Nat → Option UInt8) (cert : Certificate) : Bool :=
  decide p.WellFormed && decide (cert.window ≤ LinuxEntry.stackExpand) &&
    decide (cert.window ≤ p.userLimit) &&
    h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ p.userLimit - cert.window)) &&
    entryObjectAt (imageMemory p h get) (BitVec.ofNat 64 h.entry) &&
    walk p.pageSize (imgAt p h) (p.userLimit - cert.window) p.userLimit (BitVec.ofNat 64 h.entry)
      cert cert.bound [] (refState p h get (p.userLimit - cert.window) p.userLimit)

/-- **The checker.** -/
def check (bytes : LEBytes) (cert : Certificate) : Bool :=
  arm64Profiles.all fun p =>
    match parseWith p bytes.length (readLEFrom bytes.get) with
    | .ok h => checkWith p h bytes.get cert
    | .error _ => false

/-! ## Soundness -/

section Sound

variable {page : Nat} {img : BitVec 64 → Bool} {lo top d : Nat} {cert : Certificate}

theorem streamsOk_sound {o : Expected} {s : State} (h : streamsOk o s = true) :
    s.stdoutBytes = [] ∧ s.stderrBytes <+: o.stderrBits := by
  simp only [streamsOk, Bool.and_eq_true, List.isEmpty_iff, List.isPrefixOf_iff_prefix] at h
  exact h

theorem exitOk_sound {o : Expected} {s : State} (h : exitOk o s = true) :
    ∃ c, s.status = .Exited c ∧ Syscall.exitStatus c.toNat = o.status ∧ s.stdoutBytes = [] ∧
      s.stderrBytes = o.stderrBits := by
  unfold exitOk at h
  split at h
  · next c hc =>
    simp only [Bool.and_eq_true, decide_eq_true_eq, List.isEmpty_iff] at h
    exact ⟨c, hc, h.1.1, h.1.2, h.2⟩
  · cases h

/-- A stopped state with the expected observation, and every state related to it. -/
theorem stop_sound {s t : State} {b : Nat} (hS : Shifted img lo top d s t)
    (h : exitOk cert.observation s = true) :
    AllSafe page (Good page cert.observation) t ∧ AllReady page b (ReadyEnd cert.observation) t := by
  obtain ⟨c, hc, hst, hout, herr⟩ := exitOk_sound h
  have hc' : t.status = .Exited c := by rw [hS.status, hc]
  have hout' : t.stdoutBytes = [] := by rw [hS.stdout, hout]
  have herr' : t.stderrBytes = cert.observation.stderrBits := by rw [hS.stderr, herr]
  have hs : t.status ≠ .Running := by rw [hc']; intro e; cases e
  exact ⟨AllSafe.stop hs (good_stopped hs hout' (herr' ▸ List.prefix_refl _)
    (.inl ⟨c, hc', hst⟩)), AllReady.stop hs ⟨c, hc', hst, hout', herr'⟩⟩

/-- The second ending at a reference state, and every state related to it. -/
theorem writeAllOk_sound {E : BitVec 64} {o : Expected} {be : Backend} {code : BitVec 16} {b : Nat}
    {s t : State} (L : Layout img lo top d) (hS : Shifted img lo top d s t)
    (h : writeAllOk page img lo top E o be code b s = true) :
    AllSafe page (Good page o) t ∧ AllReady page b (ReadyEnd o) t := by
  unfold writeAllOk at h
  simp only [Bool.and_eq_true, decide_eq_true_eq, List.isEmpty_iff] at h
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨hw, hb⟩, hwall⟩, hbytes⟩, htail⟩, hst⟩, hout⟩, -⟩, -⟩ := h
  split at hbytes
  · next bytes hrd =>
    simp only [decide_eq_true_eq] at hbytes
    have hw' := writeAllCall_shift L hS hw hwall
    have himg : ∀ j < (s.readReg64 (.gpr 1#5)).toNat,
        img (BitVec.ofNat 64 ((s.readReg64 (.gpr 0#5)).toNat + j)) = true := by
      simp only [wallOk, Bool.and_eq_true, List.all_eq_true, List.mem_range] at hwall
      exact hwall.2
    have hrd' : readBytes t.mem (t.readReg64 (.gpr 0#5)).toNat (t.readReg64 (.gpr 1#5)).toNat =
        some bytes := by
      rw [hS.gpr, hS.gpr, hS.mem.readBytes himg, hrd]
    have htail' : tailAt .exit code t.mem (t.readReg64 (.gpr 0x1e#5)) = true := by
      rw [hS.gpr, hS.mem.tailAt, htail]
    obtain ⟨hsafe, hready⟩ := writeAll_end hw' hrd' htail' hst (by rw [hS.stdout, hout])
      (by rw [hS.stderr, hbytes])
    refine ⟨hsafe, hready.mono ?_ fun _ h => h⟩
    rw [hS.gpr]; exact hb
  · cases hbytes

theorem runOk_sound {s : State} (h : runOk img lo top cert s = true) :
    (∀ w, fetch s = some w → udfWord w = false) ∧ stepOk img lo top s = true ∧
      s.stdoutBytes = [] ∧ s.stderrBytes <+: cert.observation.stderrBits ∧ detAt s = true := by
  simp only [runOk, Bool.and_eq_true] at h
  obtain ⟨⟨⟨hu, hok⟩, hst⟩, hdet⟩ := h
  refine ⟨fun w hf => ?_, hok, (streamsOk_sound hst).1, (streamsOk_sound hst).2, hdet⟩
  unfold noUdfAt at hu
  rw [hf] at hu
  simpa using hu

/-- **The checked reference run carries the claim to every related state.** -/
theorem walk_sound {E : BitVec 64} (L : Layout img lo top d) :
    ∀ {b : Nat} {seen : List (Nat × Form)} {s : State}, walk page img lo top E cert b seen s = true →
      ∀ t, Shifted img lo top d s t →
        AllSafe page (Good page cert.observation) t ∧ AllReady page b (ReadyEnd cert.observation) t
  | b, seen, s, h, t, hS => by
    unfold walk at h
    split at h
    · next run =>
      rw [Bool.or_eq_true] at h
      rcases h with he | h
      · rw [Bool.and_eq_true] at he
        have he := he.1
        unfold endsAt at he
        split at he
        · cases he
        · exact writeAllOk_sound L hS he
      · match b, h with
        | b + 1, h =>
          rw [Bool.and_eq_true] at h
          obtain ⟨hrun, hn⟩ := h
          obtain ⟨hudf, hok, hout, herr, hdet⟩ := runOk_sound hrun
          split at hn
          · next f s' _ hs' =>
            split at hn
            · next seen' _ =>
              obtain ⟨hstep, -, huniq⟩ := det_step hdet hs'
              have hgood : Good page cert.observation s :=
                good_running run ⟨s', hstep⟩ hudf hout herr
              have ih := walk_sound L hn
              refine ⟨safe_cover L hok (fun u hu => good_shift L hu (fun _ => hok) hgood)
                  (fun v hv u hu => ?_) hS,
                ready_cover L hok ⟨s', hstep⟩ (fun v hv u hu => ?_) hS⟩
              · rw [huniq v hv] at hu; exact (ih u hu).1
              · rw [huniq v hv] at hu; exact (ih u hu).2
            · cases hn
          · cases hn
    · simp only [Bool.and_eq_true] at h
      exact stop_sound hS h.1.2

end Sound

theorem checkWith_sound {p : Profile} {h : Headers} {get : Nat → Option UInt8} {cert : Certificate}
    (ok : checkWith p h get cert = true) {l : Launch} (vdso : BitVec 64 → BitVec 8)
    (adm : Admissible .aarch64 p h l) (prov : StackProvision .aarch64 p h l cert.window) :
    RunsRefine p.pageSize cert.bound (ofEntry (entryState .aarch64 p h get l) vdso) cert.observation := by
  simp only [checkWith, Bool.and_eq_true, decide_eq_true_eq] at ok
  obtain ⟨⟨⟨⟨⟨wf, -⟩, hw⟩, hseg⟩, -⟩, hwalk⟩ := ok
  have h16 : p.userLimit % 16 = 0 := by
    have := wf.limitAligned
    rcases wf.pageSize with e | e | e <;> rw [e] at this <;> omega
  obtain ⟨hS, L⟩ := entry_shifted (get := get) (lo := p.userLimit - cert.window) (top := p.userLimit)
    vdso adm wf (by have := LinuxEntry.stackRoom_of_provision adm prov; omega) (by omega) wf.below64 adm.topBelowLimit h16 hseg
  obtain ⟨hsafe, hready⟩ := walk_sound L hwalk _ hS
  exact runsRefine_of hsafe hready

/-- **The checker's soundness**: for every arm64 profile the reader accepts the image, and every
admissible launch whose provisioned stack reaches the certificate's window below the stack pointer
(`LinuxEntry.StackProvision`) and every choice of the vDSO's bytes runs as the certificate claims. -/
theorem check_sound (bytes : LEBytes) (cert : Certificate) (ok : check bytes cert = true) :
    ∀ p ∈ arm64Profiles, ∃ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h ∧
      ∀ l vdso, Admissible .aarch64 p h l → StackProvision .aarch64 p h l cert.window →
        RunsRefine p.pageSize cert.bound (ofEntry (entryState .aarch64 p h bytes.get l) vdso)
          cert.observation := by
  intro p hp
  have hc := List.all_eq_true.mp ok p hp
  split at hc
  · next h hparse => exact ⟨h, hparse, fun l vdso adm prov => checkWith_sound hc vdso adm prov⟩
  · cases hc

/-- **O-IW for a checked image**: no execution reaches a running state whose fetched word is a
UDF word (among them `abort`'s `udf #0`). -/
theorem noAbort {bytes : LEBytes} {cert : Certificate} (ok : check bytes cert = true) :
    ∀ p ∈ arm64Profiles, ∃ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h ∧
      ∀ l vdso, Admissible .aarch64 p h l → StackProvision .aarch64 p h l cert.window →
        ∀ u, Steps p.pageSize (ofEntry (entryState .aarch64 p h bytes.get l) vdso) u →
          u.status = .Running → ∀ w, fetch u = some w → udfWord w = false := by
  intro p hp
  obtain ⟨h, hparse, hall⟩ := check_sound bytes cert ok p hp
  exact ⟨h, hparse, fun l vdso adm prov u hu => (hall l vdso adm prov).noUdf u hu⟩

/-! ## Rows have distinct addresses -/

theorem not_mem_of_lookup {a : Nat} : ∀ {seen : List (Nat × Form)}, seen.lookup a = none → a ∉ seen.map Prod.fst
  | [], _ => by simp
  | (k, v) :: seen, h => by
    simp only [List.lookup_cons] at h
    split at h
    · cases h
    · rename_i hk
      simp only [List.map_cons, List.mem_cons, not_or]
      exact ⟨fun e => by simp [e] at hk, not_mem_of_lookup h⟩

theorem record_nodup {seen seen' : List (Nat × Form)} {a : Nat} {f : Form}
    (h : record seen a f = some seen') (nd : (seen.map Prod.fst).Nodup) : (seen'.map Prod.fst).Nodup := by
  unfold record at h
  split at h
  · split at h
    · cases h; exact nd
    · cases h
  · rename_i hl
    cases h
    simp only [List.map_append, List.map_cons, List.map_nil]
    exact List.nodup_append.mpr ⟨nd, by simp, fun x hx y hy => by
      simp only [List.mem_singleton] at hy
      subst hy
      exact fun e => not_mem_of_lookup hl (e ▸ hx)⟩

theorem walk_nodup {page : Nat} {img : BitVec 64 → Bool} {lo top : Nat} {E : BitVec 64} {cert : Certificate} :
    ∀ (b : Nat) (seen : List (Nat × Form)) (s : State), walk page img lo top E cert b seen s = true →
      (seen.map Prod.fst).Nodup → (cert.code.map Prod.fst).Nodup := by
  intro b
  induction b with
  | zero =>
    intro seen s h nd
    unfold walk at h
    split at h
    · simp only [Bool.or_false, Bool.and_eq_true, decide_eq_true_eq] at h
      rw [← h.2]; exact nd
    · simp only [Bool.and_eq_true, decide_eq_true_eq] at h
      rw [← h.2]; exact nd
  | succ b ih =>
    intro seen s h nd
    unfold walk at h
    split at h
    · simp only [Bool.or_eq_true, Bool.and_eq_true, decide_eq_true_eq] at h
      rcases h with ⟨-, rfl⟩ | ⟨-, h⟩
      · exact nd
      · split at h
        · split at h
          · exact ih _ _ h (record_nodup (by assumption) nd)
          · cases h
        · cases h
    · simp only [Bool.and_eq_true, decide_eq_true_eq] at h
      rw [← h.2]; exact nd

/-- **Every certificate `check` accepts has distinct addresses.** -/
theorem check_nodup {bytes : LEBytes} {cert : Certificate} (ok : check bytes cert = true) :
    (cert.code.map Prod.fst).Nodup := by
  unfold check at ok
  have first := List.all_eq_true.mp ok Elf64.aarch64Linux (List.mem_cons_self ..)
  split at first
  · simp only [checkWith, Bool.and_eq_true] at first
    exact walk_nodup _ _ _ first.2 List.nodup_nil
  · cases first

/-! ## The stubs are the entry object's words -/

/-- **An accepted image holds the entry object at its entry**, under every profile. -/
theorem check_entry {bytes : LEBytes} {cert : Certificate} (ok : check bytes cert = true) :
    ∀ p ∈ arm64Profiles, ∃ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h ∧
      entryObjectAt (imageMemory p h bytes.get) (BitVec.ofNat 64 h.entry) = true := by
  intro p hp
  have hc := List.all_eq_true.mp ok p hp
  split at hc
  · next h hparse =>
    simp only [checkWith, Bool.and_eq_true] at hc
    exact ⟨h, hparse, hc.1.2⟩
  · cases hc

/-- **The `write` and `_exit` stubs the second ending requires are the entry object's**: the
vendored decoder's reading of the entry object's fixed words is `_start`'s three, the instructions
`Arm64WriteAll.writeStub` lists, those `Arm64WriteAll.exitStub` lists followed by `_exit`'s
`udf #0`, and `abort`'s `udf #0`. -/
theorem stubs_entryWords :
    (NativeEntry.fixedWords NativeEntry.aarch64Linux).map EntryWords.decodeWord =
      [some (EntryWords.movzX8Instr 94#16), some svc0, none] ++
        Arm64WriteAll.writeStub.map (fun e => some e.2) ++
        Arm64WriteAll.exitStub.map (fun e => some e.2) ++ [none, none] := by
  rw [EntryWords.fixedWords_decode]
  rfl

/-! ## Producing a certificate

One walk (`follow`) serves both producers: it follows the reference run until a running state where
its stop test gives a value, or a state that is not running, recording the footprint, the lowest
stack address and the steps. `certify` stops it at the given ending; `certificateOf` stops it at the
first ending the run reaches and reads the ending and observation there. -/

/-- Where `follow` ends: at a running state where the stop test gave `a`, or at the state `s`, which
is not running. -/
inductive Reached (α : Type) where
  | stopped (a : α)
  | halted (s : State)

/-- **The reference run, followed** for at most `fuel` steps from `s`, stopping at a running state
where `stopAt`, given the steps left, gives a value: where it ends (`Reached`),
its footprint (each executed address with its form, in first-execution order), its lowest stack
address and its steps; `none` if the fuel runs out, or a state is not deterministic (`detAt`: a
`write` system call, whose buffer it never reads), has no form or has no next state. -/
def follow {α : Type} (page : Nat) (stopAt : Nat → State → Option α) :
    Nat → State → List (Nat × Form) → Nat → Nat → Option (Reached α × List (Nat × Form) × Nat × Nat)
  | fuel, s, code, low, steps =>
    let low := min low s.sp.toNat
    if s.status = .Running then
      match stopAt fuel s with
      | some a => some (.stopped a, code, low, steps)
      | none =>
        match fuel with
        | 0 => none
        | fuel + 1 =>
          if detAt s then
            match formAt s, next page .full s with
            | some f, some t =>
              follow page stopAt fuel t
                (if (code.lookup s.pc.toNat).isSome then code else code ++ [(s.pc.toNat, f)]) low (steps + 1)
            | _, _ => none
          else none
    else some (.halted s, code, low, steps)

/-- At a call of `be`'s `write_all` at `s`: the lowest stack address of its frame and the steps the
ending adds (the write loop's and the tail's). -/
def writeAllFoot (be : Backend) (s : State) : Nat × Nat :=
  ((s.sp - BitVec.ofNat 64 be.frame).toNat, Tail.cost .exit + be.cost (s.readReg64 (.gpr 1#5)).toNat)

/-- **A certificate for `bytes`** with the observation `o` and the ending `ending`, computed by
following the reference run under the 4 KiB profile with a window of `probe` bytes, for at most
`fuel` steps, to that ending; `check` verifies it. -/
def certify (bytes : LEBytes) (o : Expected) (ending : Ending) (probe fuel : Nat) :
    Option Certificate :=
  match parseWith aarch64Linux bytes.length (readLEFrom bytes.get) with
  | .ok h =>
    let top := aarch64Linux.userLimit
    let stopAt (_ : Nat) (s : State) : Option (Nat × Nat) :=
      match ending with
      | .stop => none
      | .writeAll be _ => if writeAllCall be aarch64Linux.pageSize s then some (writeAllFoot be s) else none
    (follow aarch64Linux.pageSize stopAt fuel (refState aarch64Linux h bytes.get (top - probe) top) []
        top 0).map
      fun (reached, code, low, steps) =>
        let (low, tail) := match reached with
          | .stopped (low', tail) => (min low low', tail)
          | .halted _ => (low, 0)
        { observation := o, window := top - low, bound := steps + tail, code, ending }
  | .error _ => none

/-! ## The image's stack demand

The demand is computed from the image's bytes alone, in one walk of the reference run (`follow`)
under the 4 KiB profile, with the largest window `check` admits (`LinuxEntry.stackExpand`), to the
first ending it reaches: a running state at the entry of a backend's `write_all` call, whose return
path `mov w0, #code; bl _exit` gives the exit code and whose buffer the rest of stderr
(`writeAllAt`), or a stopped state that exits. `certificateOf` is the certificate of that walk, and
`demand` is its window when `check` accepts it, `none` otherwise (no ending within `demandFuel`
steps, a first `write_all` call whose steps, the write loop's and the tail's, do not fit in the
steps left, a `write` system call reached before an ending, an ending other than an exit, or a
certificate `check` refuses). The walk reads no buffer but that of a `write_all` call whose steps
fit in the steps left: it stops at the first `write_all` call, and refuses every `write` system
call before stepping it (`detAt`, as `walk` does). `demand_spec`: a demand is
the window of a certificate `check` accepts for the bytes. `stackDemand` is `demand` on a file's
bytes, which `stackDemand_of_agree` moves to any `LEBytes` reading the same bytes. -/

/-- The bytes of a stream, as `Expected` records them. -/
def streamBytes (bits : List (BitVec 8)) : List UInt8 := bits.map fun b => UInt8.ofNat b.toNat

/-- **The second ending at the running state `s`, with `b` steps left**: `none` if no backend's
`write_all` is called at `s`; otherwise, for the first backend whose `write_all` is called there,
`some` of the backend, the ending, with the exit code of the instruction at the return address, and
the observation, with stderr followed by the call's buffer, or `some none` (the walk stops and
refuses) if the call's steps do not fit in `b`, which is checked before any byte of its buffer is
read, or its return address holds no move-wide or its buffer is not readable. -/
def writeAllAt (page b : Nat) (s : State) : Option (Option (Backend × Ending × Expected)) :=
  [Backend.llvm, Backend.lcb].findSome? fun be =>
    if writeAllCall be page s then
      some (if (writeAllFoot be s).2 ≤ b then
        match decodedAt s.mem (s.readReg64 (.gpr 0x1e#5)),
            readBytes s.mem (s.readReg64 (.gpr 0#5)).toNat (s.readReg64 (.gpr 1#5)).toNat with
        | some (.moveWide _ _ _ code _), some bytes =>
          some (be, .writeAll be code, ⟨Syscall.exitStatus code.toNat, streamBytes s.stderrBytes ++ bytes⟩)
        | _, _ => none
      else none)
    else none

/-- The steps `certificateOf` follows the reference run for. -/
def demandFuel : Nat := 65536

/-- **The demand walk** on the parsed headers `h` of the bytes `get`: the reference run followed
once (`follow`) under the 4 KiB profile with the largest window `check` admits, stopping at the
first `write_all` call (`writeAllAt`) with its ending, observation, frame bottom and steps, or with
`none` if the call is refused. -/
def demandWalk (h : Headers) (get : Nat → Option UInt8) :
    Option (Reached (Option (Ending × Expected × Nat × Nat)) × List (Nat × Form) × Nat × Nat) :=
  let top := aarch64Linux.userLimit
  follow aarch64Linux.pageSize
    (fun b s => (writeAllAt aarch64Linux.pageSize b s).map
      (Option.map fun (be, ending, o) => (ending, o, writeAllFoot be s)))
    demandFuel (refState aarch64Linux h get (top - LinuxEntry.stackExpand) top) [] top 0

/-- **The certificate the image's bytes determine**: the certificate of the demand walk
(`demandWalk`), at the first ending it reaches, with that ending's observation (`writeAllAt`, or the
exit status and stderr of a stopped state that exits). -/
def certificateOf (bytes : LEBytes) : Option Certificate :=
  match parseWith aarch64Linux bytes.length (readLEFrom bytes.get) with
  | .ok h =>
    let top := aarch64Linux.userLimit
    match demandWalk h bytes.get with
    | some (.stopped (some (ending, o, low', tail)), code, low, steps) =>
      some { observation := o, window := top - min low low', bound := steps + tail, code, ending }
    | some (.stopped none, _, _, _) => none
    | some (.halted s, code, low, steps) =>
      match s.status with
      | .Exited c =>
        let o : Expected := ⟨Syscall.exitStatus c.toNat, streamBytes s.stderrBytes⟩
        some { observation := o, window := top - low, bound := steps, code, ending := .stop }
      | _ => none
    | none => none
  | .error _ => none

/-- **The image's stack demand**: the window of the certificate its bytes determine
(`certificateOf`), when `check` accepts it. -/
def demand (bytes : LEBytes) : Option Nat :=
  match certificateOf bytes with
  | some cert => if check bytes cert then some cert.window else none
  | none => none

/-- **A demand is the window of a certificate `check` accepts**, the one the bytes determine. -/
theorem demand_spec {bytes : LEBytes} {k : Nat} :
    demand bytes = some k ↔
      ∃ cert, certificateOf bytes = some cert ∧ check bytes cert = true ∧ cert.window = k := by
  unfold demand
  constructor
  · intro h
    split at h
    · next cert hc =>
      split at h
      · next ok => cases h; exact ⟨cert, hc, ok, rfl⟩
      · cases h
    · cases h
  · rintro ⟨cert, hc, ok, rfl⟩
    rw [hc]
    simp [ok]

/-- The demand reads the bytes only through their length and `get`. -/
theorem demand_congr {a b : LEBytes} (length : a.length = b.length) (get : a.get = b.get) :
    demand a = demand b := by
  unfold demand certificateOf check
  rw [length, get]

/-- **The image's stack demand**, from the file's exact bytes (`demand`). The registered
aarch64-linux reference's demand (`ImageTheorem.aarch64LinuxReference`). Irreducible, so that
elaboration compares it by name instead of running it; the kernel still evaluates it. -/
@[irreducible] def stackDemand (file : ByteArray) : Option Nat := demand (LEBytes.ofByteArray file)

/-- The demand of a file is that of any `LEBytes` reading the same bytes. -/
theorem stackDemand_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) : stackDemand file = demand bytes := by
  unfold stackDemand
  have hget : (LEBytes.ofByteArray file).get = bytes.get :=
    funext fun i => (LEBytes.get_ofByteArray file i).trans (agree i)
  have hlen : (LEBytes.ofByteArray file).length = bytes.length := by
    rw [← LEBytes.size_of_agree agree, ← LEBytes.size_of_agree fun i =>
      (LEBytes.get_ofByteArray file i).symm]
  exact demand_congr hlen hget

/-- **A file's demand is the window of a certificate `check` accepts on its bytes.** -/
theorem stackDemand_spec {file : ByteArray} {bytes : LEBytes} {k : Nat}
    (agree : ∀ i, file.data[i]? = bytes.get i) (h : stackDemand file = some k) :
    ∃ cert, certificateOf bytes = some cert ∧ check bytes cert = true ∧ cert.window = k :=
  demand_spec.mp ((stackDemand_of_agree agree).symm.trans h)

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Check.follow.eq_def

end Concrete.NativeImage.Arm64Check
