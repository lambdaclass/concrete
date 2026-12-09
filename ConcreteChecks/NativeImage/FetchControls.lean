import Concrete.NativeImage.Elf64
import ConcreteChecks.NativeImage.Fixtures

/-!
# Whole-image instruction fetch on the real slice-0 images: kernel cost (R-0754)

For each committed image (whole, as `LEBytes`), the kernel parses it with the reader and fetches
every file byte of every executable segment through the checker's instruction fetch
(`Elf64.Headers.codeByte`, the definition `Image.codeByte` applies to the file), requiring each to
be the image's byte at the same distance from `p_offset`. That property is already a theorem for
every image (`Elf64.codeByte_file`); these controls measure what a kernel pays to replay a
whole-image fetch, the cost the round-4 decoder's kernel-checked runs build on.

The walk is a flat `List.all` over the addresses: one `Headers.fetch` of a whole code segment nests
one kernel reduction per byte: the x86-64 `answer` LCB text (3061 bytes) replays, the arm64 `trap`
LCB text (5296 bytes) exceeds the kernel's recursion limit, so whole-image walks must not recurse
through `fetch`.

Measured on 2026-12-09 (`lake build`, `LEAN_NUM_THREADS=4`, x86-64 Linux workstation): the eight
controls take 19 s, about 0.6 ms per code byte (x86-64: 3061, 2805, 4158 and 3134 code bytes, 1.4 to
2.4 s each; arm64: 4308, 4068, 5296 and 4480 bytes, 2.5 to 3.8 s). The parse is about 30 ms of
that. Fetching alone (`isSome`) is about 0.22 ms per byte, most of it the segment lookup;
comparing each fetched `UInt8` with the file's adds about 0.5 ms per byte. For comparison, the
same x86-64 image as a `ByteArray` literal needs `maxRecDepth` raised just to elaborate (an
option, which the trust rules ban), then 3.5 s to parse instead of 30 ms.
-/

namespace ConcreteChecks.NativeImage.FetchControls

open Concrete.NativeImage.Elf64
open ConcreteChecks.NativeImage.Fixtures

/-- The reader accepts `image`, and every file byte of each executable segment fetches as the
image's byte. -/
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
