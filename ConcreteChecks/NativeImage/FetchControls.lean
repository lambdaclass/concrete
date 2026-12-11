import Concrete.NativeImage.Elf64
import ConcreteChecks.NativeImage.Fixtures

/-!
# Whole-image instruction fetch on the real slice-0 images: kernel cost (R-0754)

For each committed image (whole, as `LEBytes`), the kernel parses it with the reader and, at every
file-backed address of every executable segment, compares the optional byte the checker's
instruction fetch reads (`Elf64.Headers.codeByte`, the definition `Image.codeByte` applies to the
file) with the optional image byte at the same distance from `p_offset`. For every successfully
parsed file, `Elf64.codeByte_file` already states that the fetch at such an address returns the
file's byte there; these controls measure what a kernel pays to replay a
whole-image fetch, the cost the round-4 decoder's kernel-checked runs build on.

The walk is a flat `List.all` over the addresses: one `Headers.fetch` of a whole code segment nests
one kernel reduction per byte: the x86-64 `answer` LCB text (3061 bytes) replays, while the
5296-byte text of the musl-linked arm64 `trap` LCB image of rounds 2 to 5 exceeded the kernel's
recursion limit, so whole-image walks must not recurse through `fetch`.

Measured on 2026-12-09 (`lake build`, `LEAN_NUM_THREADS=4`, x86-64 Linux workstation), with the
musl-linked images of that date: the eight controls took 19 s, about 0.6 ms per code byte. The parse
is about 30 ms of that. Fetching alone (`isSome`) is about 0.22 ms per byte, most of it the segment
lookup; comparing each fetched `UInt8` with the file's adds about 0.5 ms per byte. For comparison,
the same x86-64 image as a `ByteArray` literal needs `maxRecDepth` raised just to elaborate (an
option, which the trust rules ban), then 3.5 s to parse instead of 30 ms.

Measured again on 2026-12-10 (same setup, Lean's profiler), after the arm64 images became
freestanding (round 6): x86-64 (3061, 2805, 4158 and 3134 code bytes) 1.9, 1.7, 3.7 and 2.3 s;
arm64 (484, 244, 1460 and 636 code bytes) 0.20, 0.13, 0.73 and 0.20 s.
-/

namespace ConcreteChecks.NativeImage.FetchControls

open Concrete.NativeImage.Elf64
open ConcreteChecks.NativeImage.Fixtures

/-- The reader accepts `image`, and at every file-backed address of each executable segment the
optional fetched byte equals the optional image byte at the corresponding file offset. -/
def fetchesCode (p : Profile) (image : LEBytes) : Bool :=
  match parseWith p image.length (readLEFrom image.get) with
  | .ok h => h.segments.all fun s => !s.executable ||
      (List.range' s.address s.fileSize).all fun addr =>
        h.codeByte p.pageSize image.get addr == image.get (s.fileOffset + (addr - s.address))
  | .error _ => false

theorem x86_64Linux_answer_lcb_fetches : fetchesCode x86_64Linux x86_64Linux_answer_lcb = true := by
  decide +kernel
theorem x86_64Linux_answer_llvm_fetches : fetchesCode x86_64Linux x86_64Linux_answer_llvm = true := by
  decide +kernel
theorem x86_64Linux_trap_lcb_fetches : fetchesCode x86_64Linux x86_64Linux_trap_lcb = true := by
  decide +kernel
theorem x86_64Linux_trap_llvm_fetches : fetchesCode x86_64Linux x86_64Linux_trap_llvm = true := by
  decide +kernel
theorem aarch64Linux_answer_lcb_fetches : fetchesCode aarch64Linux aarch64Linux_answer_lcb = true := by
  decide +kernel
theorem aarch64Linux_answer_llvm_fetches : fetchesCode aarch64Linux aarch64Linux_answer_llvm = true := by
  decide +kernel
theorem aarch64Linux_trap_lcb_fetches : fetchesCode aarch64Linux aarch64Linux_trap_lcb = true := by
  decide +kernel
theorem aarch64Linux_trap_llvm_fetches : fetchesCode aarch64Linux aarch64Linux_trap_llvm = true := by
  decide +kernel

end ConcreteChecks.NativeImage.FetchControls
