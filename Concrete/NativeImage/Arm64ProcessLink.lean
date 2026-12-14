import Concrete.NativeImage.Arm64Process

/-!
# Every process execution is a decoded execution (R-0754, milestone 2, step 5)

`Arm64Process.process` loads a file with its own reader and loading rule. The decoded machine
(`machine`, through `decode`) is the final-image checker's view: the checker's ELF reader
(`Elf64.parseWith`) accepts the file under every arm64 profile, and the machine starts at the
checker's entry state (`Arm64Svc.ofEntry` of `LinuxEntry.entryState` of the parsed headers), from
which `Arm64Check.check_sound` reasons. Both take the same steps and read the same observations,
safety and trace (`Arm64Process.semantics`); they differ only in where they start.

`initial_eq` proves the two starts equal for every file the checker's reader accepts under a
profile and every environment on that profile: the same program counter and stack pointer, and the
same memory at every address (the same stack bytes, the vDSO, and each load's bytes and
permissions, where the process reads the last load holding an address and the reader the first:
the reader refuses loads that share a page). So every execution of the process in scope (a profile
the checker covers, a file `decode` accepts) is an execution of the decoded machine, with the same
observable prefixes, faults, results, maximal runs and progress, and conversely (`finite_iff`,
`diverges_iff`, `covered`). Every refinement contract into one is the same contract into the other
(`prefixSafety_iff`, `maximalRefinement_iff`, `observes_iff`, `stuck_iff`), so the image claim is
proved over the decoded machine, where the checker reasons, and carried to the process
(`Arm64Claim.imageCorrect`); and the three image premises relating them
(`ImageTheorem.ImagePremises.decoder`, `decodedExecution`, `decodedLiveness`) reduce to the process's
own safety and progress (`decoderPrefixSafety`, `decodedMaximalRefinement`, `decodedLiveness`).
-/

namespace Concrete.NativeImage.Arm64ProcessLink

open Arm64
open ConcreteSpec.Transition
open Concrete.NativeImage.Elf64
open Concrete.NativeImage.LinuxEntry (Launch entryState cellAt)
open Concrete.NativeImage.Arm64Svc (ofEntry entryMemory cellPerm)
open Concrete.NativeImage.Arm64Process

/-! ## The process's reader is the checker's -/

theorem field_eq (file : ByteArray) : ∀ off n, field file off n = readLE file off n
  | _, 0 => rfl
  | off, n + 1 => by
    simp only [field, field_eq file (off + 1) n, readLE, readLEFrom, byte]

theorem loadsFrom_eq (file : ByteArray) :
    ∀ off n, loadsFrom file off n = (rows (readLE file) off n).filterMap Phdr.load?
  | _, 0 => rfl
  | off, n + 1 => by
    rw [loadsFrom, rows, List.filterMap_cons, loadsFrom_eq file (off + 56) n]
    unfold Phdr.load?
    simp only [phdrAt, field_eq, PT_LOAD, Phdr.toSegment]
    by_cases hc : readLE file off 4 = 1 <;> simp [hc]

/-- `foldl` keeping the last match is the first match of the reversed list. -/
theorem foldl_last {α β : Type} (P : α → Bool) (f : α → β) :
    ∀ (l : List α) (acc : β), l.foldl (fun acc s => if P s then f s else acc) acc =
      ((l.reverse.find? P).map f).getD acc
  | [], _ => rfl
  | a :: rest, acc => by
    rw [List.foldl_cons, foldl_last P f rest, List.reverse_cons, List.find?_append]
    cases h : rest.reverse.find? P with
    | some s => rfl
    | none =>
      simp only [Option.none_or, List.find?_cons, List.find?_nil]
      cases P a <;> rfl

theorem phdrAddress_eq (file : ByteArray) :
    phdrAddress file = linuxPhdrAddr (phoff file) (loads file) := by
  unfold phdrAddress linuxPhdrAddr
  exact (foldl_last (fun s => s.holdsOffset (phoff file)) (fun s => phoff file - s.fileOffset + s.address)
    (loads file) 0).symm

/-- The header values the launch model reads are the parsed headers'. -/
theorem launchHeaders_eq {p : Profile} {file : ByteArray} {h : Headers}
    (ok : parseWith p file.size (readLE file) = .ok h) :
    launchHeaders file = { h with stack := ⟨0, 0, 0, 0, 0, 0, 0⟩, phdrRow := none, tls := none } := by
  have f := parseWith_facts ok
  have hloads : loads file = h.segments := by
    rw [f.segments, loads, loadsFrom_eq, phoff, phnum, field_eq, field_eq]
  have hpo : phoff file = h.phoff := by rw [f.phoff, phoff, field_eq]
  unfold launchHeaders
  rw [phdrAddress_eq, hloads, hpo, ← parseWith_phdrAddress ok, entry, field_eq, ← f.entry, phnum,
    field_eq, ← f.phnum]

/-- The launch model reads only the header values `launchHeaders` carries. -/
theorem admissible_iff {a : LinuxEntry.Arch} {p : Profile} {h : Headers} {l : Launch} {st : Phdr}
    {r t : Option Phdr} :
    LinuxEntry.Admissible a p { h with stack := st, phdrRow := r, tls := t } l ↔
      LinuxEntry.Admissible a p h l :=
  ⟨fun w => ⟨w.arch, w.x86Page, w.argv, w.envp, w.execfn, w.random, w.alignShift, w.topAligned,
      w.topBelowLimit, w.lowAligned, w.stringsFit, w.frameFits, w.aboveSegments, w.argsLimit,
      w.argPagesFit, w.provisioned, w.growthFits, w.vdso, w.values⟩,
    fun w => ⟨w.arch, w.x86Page, w.argv, w.envp, w.execfn, w.random, w.alignShift, w.topAligned,
      w.topBelowLimit, w.lowAligned, w.stringsFit, w.frameFits, w.aboveSegments, w.argsLimit,
      w.argPagesFit, w.provisioned, w.growthFits, w.vdso, w.values⟩⟩

/-! ## The loaded memory is the checker's -/

/-- At most one element of `l` satisfies `P`: the first and the last match agree. -/
theorem find?_reverse {α : Type} {P : α → Bool} {l : List α}
    (unique : ∀ s ∈ l, ∀ t ∈ l, P s = true → P t = true → s = t) : l.reverse.find? P = l.find? P := by
  cases hf : l.find? P with
  | none =>
    rw [List.find?_eq_none] at hf ⊢
    exact fun s hs => hf s (List.mem_reverse.mp hs)
  | some t =>
    have ht := List.mem_of_find?_eq_some hf
    have hp := List.find?_some hf
    cases hr : l.reverse.find? P with
    | none => exact absurd hp (List.find?_eq_none.mp hr t (List.mem_reverse.mpr ht))
    | some u =>
      exact congrArg some (unique u (List.mem_reverse.mp (List.mem_of_find?_eq_some hr)) t ht
        (List.find?_some hr) hp)

/-- The pages `mapping` reads are the reader's (`Segment.pagesContain`), on the arm64 page sizes. -/
theorem pages_eq {page : Nat} (hp : page = 4096 ∨ page = 16384 ∨ page = 65536) (s : Segment) (addr : Nat) :
    decide (mapStart page s ≤ addr ∧ addr < mapEnd page s) = s.pagesContain page addr := by
  unfold Segment.pagesContain mapStart mapEnd Segment.pageStart Segment.pageEnd Segment.endAddress
  rcases hp with rfl | rfl | rfl <;> congr 1 <;> apply propext <;> omega

theorem mapping_eq {page : Nat} (hp : page = 4096 ∨ page = 16384 ∨ page = 65536) {l : List Segment}
    (disjoint : l.Pairwise (fun a b => a.pageEnd page ≤ b.pageStart page)) (addr : Nat) :
    mapping page l addr = l.find? (fun s => s.pagesContain page addr) := by
  unfold mapping
  simp only [pages_eq hp]
  exact find?_reverse fun s hs t ht cs ct => eq_of_pairwise_disjoint disjoint hs ht cs ct

theorem loadByte_eq {p : Profile} {size : Nat} {s : Segment} (file : ByteArray)
    (hp : p.pageSize = 4096 ∨ p.pageSize = 16384 ∨ p.pageSize = 65536) (valid : Segment.Valid p size s)
    {addr : Nat} (hc : s.pagesContain p.pageSize addr = true) :
    loadByte file p.pageSize s addr = s.loadedByte (fun i => file.data[i]?) p.pageSize addr := by
  have hcong := valid.congruent
  simp only [Segment.pagesContain, decide_eq_true_eq] at hc
  unfold loadByte Segment.loadedByte
  have hstart : mapStart p.pageSize s = s.pageStart p.pageSize := by
    unfold mapStart Segment.pageStart
    rcases hp with e | e | e <;> rw [e] <;> omega
  rw [hstart]
  have hmod : s.address % p.pageSize ≤ s.fileOffset := by
    rw [hcong]; exact Nat.mod_le _ _
  unfold Segment.pageStart at hc ⊢
  have hle := Nat.mod_le s.address p.pageSize
  by_cases hz : s.fileSize = 0
  · simp [hz]
  · have hiff : s.fileOffset - s.address % p.pageSize + (addr - (s.address - s.address % p.pageSize)) <
        s.fileOffset + s.fileSize ↔ addr < s.address + s.fileSize := by omega
    by_cases hm : s.memorySize = s.fileSize
    · simp [hz, hm]
    · by_cases ha : addr < s.address + s.fileSize
      · simp [hz, ha, hiff.mpr ha]
      · simp [hz, ha, hm, show ¬ s.fileSize = s.memorySize from fun e => hm e.symm, mt hiff.mp ha]

theorem loadPerm_eq {p : Profile} {size : Nat} {s : Segment} (valid : Segment.Valid p size s) :
    loadPerm s = cellPerm s.writable s.executable := by
  have hr := valid.readable
  unfold Segment.readable at hr
  simp only [loadPerm, cellPerm, Segment.writable, Segment.executable, hr]

/-- **The process starts where the decoded machine starts**, for every file the checker's reader
accepts under the environment's profile. -/
theorem initial_eq {file : ByteArray} {env : Env} {h : Headers}
    (ok : parseWith env.profile file.size (readLE file) = .ok h) :
    initialState file env =
      ofEntry (entryState .aarch64 env.profile h (fun i => file.data[i]?) env.launch) env.vdso := by
  have hH := launchHeaders_eq ok
  have wf := (parseWith_facts ok).header.profile
  have disjoint := parseWith_pairwise_disjoint ok
  have hloads : loads file = h.segments := congrArg Headers.segments hH
  have e1 : entry file = h.entry := by rw [entry, field_eq, ← (parseWith_facts ok).entry]
  have e2 : LinuxEntry.stackPointer .aarch64 env.profile (launchHeaders file) env.launch =
      LinuxEntry.stackPointer .aarch64 env.profile h env.launch := by
    rw [hH]; rfl
  have e3 : memory file env =
      entryMemory (entryState .aarch64 env.profile h (fun i => file.data[i]?) env.launch) env.vdso := by
    unfold memory entryMemory entryState
    congr 1
    funext a
    simp only [cell, cellAt, hH, hloads]
    split
    · rfl
    · split
      · rfl
      · rw [mapping_eq wf.pageSize disjoint]
        unfold Headers.segmentAt
        cases hs : h.segments.find? (fun s => s.pagesContain env.profile.pageSize a.toNat) with
        | none => rfl
        | some s =>
          have mem := List.mem_of_find?_eq_some hs
          have valid := parseWith_valid ok s mem
          have hc := List.find?_some hs
          simp only [Option.map_some, loadPerm_eq valid, loadByte_eq file wf.pageSize valid hc]
  unfold initialState ofEntry entryState
  rw [e1, e2, e3]
  rfl

/-! ## The decoded machine -/

/-- **The checker's decoding**: the file, when its reader accepts it under every arm64 profile. -/
def decode (file : ByteArray) : Option ByteArray :=
  if arm64Profiles.all (fun p => (parseWith p file.size (readLE file)).isOk) then some file else none

/-- The state of a launch the reader refuses: a fault, with no step and no result. -/
def notLoaded : State := { status := .Exception "image not loaded" }

/-- The checker's entry state of a decoded file under the environment's profile. -/
def decodedInitial : Option ByteArray × Env → State
  | (some file, env) =>
    match parseWith env.profile file.size (readLE file) with
    | .ok h => ofEntry (entryState .aarch64 env.profile h (fun i => file.data[i]?) env.launch) env.vdso
    | .error _ => notLoaded
  | (none, _) => notLoaded

/-- **The decoded machine**: the process's steps and observations from the checker's entry state. -/
def machine : Semantics (Option ByteArray × Env) := semantics decodedInitial (·.2)

def decodedProcess : Semantics (ByteArray × Env) :=
  machine.onInput fun (image, env) => (decode image, env)

/-- **In scope, the process starts where the decoded machine does.** -/
theorem covered {file : ByteArray} {env : Env} (hp : env.profile ∈ arm64Profiles)
    (hd : decode file = some file) : initialState file env = decodedInitial (decode file, env) := by
  rw [hd]
  unfold decode at hd
  split at hd
  · next hall =>
    have := List.all_eq_true.mp hall env.profile hp
    show _ = match parseWith env.profile file.size (readLE file) with
      | .ok h => _ | .error _ => _
    cases hparse : parseWith env.profile file.size (readLE file) with
    | ok h => exact initial_eq hparse
    | error e => rw [hparse] at this; cases this
  · cases hd

theorem finite_iff {file : ByteArray} {env : Env} (hp : env.profile ∈ arm64Profiles)
    (hd : decode file = some file) (q : State) :
    process.finite (file, env) q ↔ decodedProcess.finite (file, env) q := by
  have hc := covered hp hd
  constructor
  · rintro ⟨start, hs, steps⟩
    exact ⟨start, show start = decodedInitial (decode file, env) from hs.trans hc, steps⟩
  · rintro ⟨start, hs, steps⟩
    exact ⟨start, show start = initialState file env from hs.trans hc.symm, steps⟩

theorem diverges_iff {file : ByteArray} {env : Env} (hp : env.profile ∈ arm64Profiles)
    (hd : decode file = some file) (run : Nat → State) :
    process.diverges (file, env) run ↔ decodedProcess.diverges (file, env) run := by
  have hc := covered hp hd
  constructor
  · rintro ⟨hs, steps⟩
    exact ⟨show run 0 = decodedInitial (decode file, env) from hs.trans hc, steps⟩
  · rintro ⟨hs, steps⟩
    exact ⟨show run 0 = initialState file env from hs.trans hc.symm, steps⟩

/-! ## The process and the decoded machine at a decoded image

In scope (a profile the checker covers and a file `decode` accepts) the process and the decoded
machine have the same executions (`finite_iff`, `diverges_iff`) and the same steps, results, safety,
traces and permitted events, so every contract over one is the same contract over the other
(`observes_iff`, `stuck_iff`, `prefixSafety_iff`, `maximalRefinement_iff`). The image premises
relating them (`ImageTheorem.ImagePremises.decoder`, `decodedExecution` and `decodedLiveness`, at
the registered reference) follow from the process's own safety and progress
(`decoderPrefixSafety`, `decodedMaximalRefinement`) and hold outright for liveness
(`decodedLiveness`). -/

/-- The decoding of a file, when it has one, is the file. -/
theorem decode_some {file decoded : ByteArray} (h : decode file = some decoded) :
    decode file = some file := by
  unfold decode at h ⊢
  split at h
  · next accepted => exact ite_eq_left accepted
  · cases h

section Bridge

variable {file : ByteArray} {env : Env} (hp : env.profile ∈ arm64Profiles)
  (hd : decode file = some file)
include hp hd

theorem observes_iff (o : Observation) :
    process.observes (file, env) o ↔ decodedProcess.observes (file, env) o :=
  ⟨fun ⟨q, f, r⟩ => ⟨q, (finite_iff hp hd q).mp f, r⟩,
   fun ⟨q, f, r⟩ => ⟨q, (finite_iff hp hd q).mpr f, r⟩⟩

theorem stuck_iff (q : State) :
    process.stuck (file, env) q ↔ decodedProcess.stuck (file, env) q :=
  ⟨fun ⟨f, n, r⟩ => ⟨(finite_iff hp hd q).mp f, n, r⟩,
   fun ⟨f, n, r⟩ => ⟨(finite_iff hp hd q).mpr f, n, r⟩⟩

theorem prefixSafety_iff {A : Type} {upper : Semantics A} {a : A} :
    Contracts.PrefixSafety upper process a (file, env) ↔
      Contracts.PrefixSafety upper decodedProcess a (file, env) :=
  ⟨fun h q f => h q ((finite_iff hp hd q).mpr f), fun h q f => h q ((finite_iff hp hd q).mp f)⟩

theorem maximalRefinement_iff {A : Type} {upper : Semantics A} {a : A} :
    Contracts.MaximalRefinement upper process a (file, env) ↔
      Contracts.MaximalRefinement upper decodedProcess a (file, env) :=
  ⟨fun ⟨results, runs, live⟩ =>
    ⟨fun q o f r => results q o ((finite_iff hp hd q).mpr f) r,
     fun run d => runs run ((diverges_iff hp hd run).mpr d),
     fun q s => live q ((stuck_iff hp hd q).mpr s)⟩,
   fun ⟨results, runs, live⟩ =>
    ⟨fun q o f r => results q o ((finite_iff hp hd q).mp f) r,
     fun run d => runs run ((diverges_iff hp hd run).mp d),
     fun q s => live q ((stuck_iff hp hd q).mp s)⟩⟩

/-- **`ImagePremises.decoder`'s refinement**, from the process's safety at its finite states. -/
theorem decoderPrefixSafety (safe : ∀ q, process.finite (file, env) q → process.safe (file, env) q) :
    Contracts.PrefixSafety decodedProcess process (file, env) (file, env) :=
  fun q f => ⟨safe q f, fun e _ => ⟨Contracts.runtimePermitted_all e, Contracts.runtimePermitted_all e⟩,
    q, (finite_iff hp hd q).mp f, safe q f, [], List.append_nil _⟩

/-- **`ImagePremises.decodedExecution`'s refinement**, from the process's progress. -/
theorem decodedMaximalRefinement (live : ∀ q, ¬ process.stuck (file, env) q) :
    Contracts.MaximalRefinement decodedProcess process (file, env) (file, env) :=
  ⟨fun q _ f r => ⟨q, (finite_iff hp hd q).mp f, r, rfl⟩,
   fun run d => ⟨run, (diverges_iff hp hd run).mp d, fun _ => Iff.rfl⟩, live⟩

/-- **`ImagePremises.decodedLiveness`**: the process observes what the decoded machine does. -/
theorem decodedLiveness (observed : ∃ o, decodedProcess.observes (file, env) o) :
    ∃ o, process.observes (file, env) o :=
  have ⟨o, h⟩ := observed
  ⟨o, (observes_iff hp hd o).mpr h⟩

end Bridge

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64ProcessLink.decode.eq_1

end Concrete.NativeImage.Arm64ProcessLink
