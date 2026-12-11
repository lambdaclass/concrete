import Concrete.Artifact.Encoding
import Concrete.CheckAnswer

open Concrete.Artifact

private def hex (value : ByteArray) : String :=
  let digits := "0123456789abcdef".toList.toArray
  String.ofList (value.toList.flatMap fun byte =>
    [digits[byte.toNat / 16]!, digits[byte.toNat % 16]!])

private def checkBytes (label : String) (actual : ByteArray) (expected : String) : Concrete.CheckAnswer.Check Unit := do
  let encoded := hex actual
  unless encoded == expected do
    Concrete.CheckAnswer.fail (s!"{label}: expected {expected}, got {encoded}")
  IO.println encoded

private def requireDigest (value : Option ByteArray) : Concrete.CheckAnswer.Check ByteArray :=
  match value with
  | some bytes => pure bytes
  | none => Concrete.CheckAnswer.fail ("SHA-256 refused test input")

private def checkHash (label : String) (message : ByteArray) (expected : String) : Concrete.CheckAnswer.Check Unit := do
  checkBytes label (← requireDigest (Sha256.hash message)) expected
  checkBytes s!"{label}, streaming" (← requireDigest (Sha256.hashStreaming message)) expected
  for width in [1, 7, 55, 56, 63, 64, 65] do
    let mut state := Sha256.Stream.empty
    for part in [0:(message.size + width - 1) / width] do
      let start := part * width
      state := state.update (message.extract start (start + width))
    let actual ← requireDigest state.finish
    unless hex actual == expected do
      Concrete.CheckAnswer.fail (s!"{label}, {width}-byte chunks: expected {expected}, got {hex actual}")

-- The transport boundary rejects raw bytes and context mismatches at elaboration.
example (_bytes : ByteArray) (_role : PayloadRole) (_slot : Nat) : True := by
  fail_if_success have _ := RecordKind.digest
  fail_if_success have _ := matchesDigest _role _slot _bytes _bytes
  trivial

example (_bytes : ByteArray) (_expected : Digest .source 0) : True := by
  fail_if_success have _ := matchesDigest .tool 0 _bytes _expected
  fail_if_success have _ := matchesDigest .source 1 _bytes _expected
  trivial

private def check (condition : Bool) (label : String) : Concrete.CheckAnswer.Check Unit := do
  unless condition do
    Concrete.CheckAnswer.fail (label)

def main : IO UInt32 := Concrete.CheckAnswer.check do
  let payload : ByteArray := ⟨#[0, 58, 255, 13, 10]⟩
  let replacement : ByteArray := ⟨#[0, 58, 254, 13, 10]⟩
  check (RecordKind.all.map RecordKind.label == ["certificate", "receipt", "facts"])
    "record label inventory changed"
  check (PayloadRole.all.map PayloadRole.label ==
    ["source", "compiler", "spec", "bir", "llvm-module", "lcb-source", "lcb-job",
     "assembly", "backend-input", "tool-input", "runtime", "site-table", "target",
     "lowering-path", "tool", "executable", "certificate", "facts", "manifest"])
    "payload label inventory changed"
  for kind in RecordKind.all do
    for other in RecordKind.all do
      if kind ≠ other then
        check ((encode kind [payload]).data != (encode other [payload]).data)
          s!"colliding record kinds {repr kind} and {repr other}"
    let fields := [PayloadRole.source.label.toUTF8, "12".toUTF8, payload]
    check ((encode kind fields).data != (digestInput .source 12 payload).data)
      s!"record kind {repr kind} overlaps the digest domain"
  check ((encodeFrames ["a".toUTF8, "12:b".toUTF8]).data !=
      (encodeFrames ["a12:b".toUTF8]).data) "split and joined fields collide"
  check ((encodeFrames ["a".toUTF8, "12:b".toUTF8]).data !=
      (encodeFrames ["a12:".toUTF8, "b".toUTF8]).data) "field boundaries collide"
  check ((encodeFrames [ByteArray.empty]).data != (encodeFrames []).data)
    "empty field disappeared"
  checkBytes "nested frames" (encodeFrames [encodeFrames [ByteArray.empty, ":".toUTF8]])
    "353a303a313a3a"
  checkBytes "receipt" (encode .receipt [ByteArray.empty, "é".toUTF8, payload])
    "436f6e63726574652f302d6465763a373a72656365697074303a323ac3a9353a003aff0d0a"
  checkBytes "empty facts" (encode .facts [])
    "436f6e63726574652f302d6465763a353a6661637473"
  checkBytes "digest preimage" (digestInput .source 12 payload)
    "436f6e63726574652f302d6465763a363a646967657374363a736f75726365323a3132353a003aff0d0a"
  let some sourceDigest := digest .source 12 payload
    | Concrete.CheckAnswer.fail ("SHA-256 refused source vector")
  checkBytes "source digest" sourceDigest.bytes
    "5d443ee518a7f11ad347da6202200909b985dfb1fe74d23069803e3c5b495438"
  checkHash "SHA-256 empty" ByteArray.empty
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  -- NIST CAVP byte-oriented SHA256ShortMsg.rsp and SHA256LongMsg.rsp.
  checkHash "NIST SHA-256 55 bytes" ⟨#[
    0x3e, 0xbf, 0xb0, 0x6d, 0xb8, 0xc3, 0x8d, 0x5b, 0xa0, 0x37, 0xf1, 0x36,
    0x3e, 0x11, 0x85, 0x50, 0xaa, 0xd9, 0x46, 0x06, 0xe2, 0x68, 0x35, 0xa0,
    0x1a, 0xf0, 0x50, 0x78, 0x53, 0x3c, 0xc2, 0x5f, 0x2f, 0x39, 0x57, 0x3c,
    0x04, 0xb6, 0x32, 0xf6, 0x2f, 0x68, 0xc2, 0x94, 0xab, 0x31, 0xf2, 0xa3,
    0xe2, 0xa1, 0xa0, 0xd8, 0xc2, 0xbe, 0x51]⟩
    "6595a2ef537a69ba8583dfbf7f5bec0ab1f93ce4c8ee1916eff44a93af5749c4"
  checkHash "NIST SHA-256 56 bytes" ⟨#[
    0x2d, 0x52, 0x44, 0x7d, 0x12, 0x44, 0xd2, 0xeb, 0xc2, 0x86, 0x50, 0xe7,
    0xb0, 0x56, 0x54, 0xba, 0xd3, 0x5b, 0x3a, 0x68, 0xee, 0xdc, 0x7f, 0x85,
    0x15, 0x30, 0x6b, 0x49, 0x6d, 0x75, 0xf3, 0xe7, 0x33, 0x85, 0xdd, 0x1b,
    0x00, 0x26, 0x25, 0x02, 0x4b, 0x81, 0xa0, 0x2f, 0x2f, 0xd6, 0xdf, 0xfb,
    0x6e, 0x6d, 0x56, 0x1c, 0xb7, 0xd0, 0xbd, 0x7a]⟩
    "cfb88d6faf2de3a69d36195acec2e255e2af2b7d933997f348e09f6ce5758360"
  checkHash "NIST SHA-256 63 bytes" ⟨#[
    0xe2, 0xf7, 0x6e, 0x97, 0x60, 0x6a, 0x87, 0x2e, 0x31, 0x74, 0x39, 0xf1,
    0xa0, 0x3f, 0xcd, 0x92, 0xe6, 0x32, 0xe5, 0xbd, 0x4e, 0x7c, 0xbc, 0x4e,
    0x97, 0xf1, 0xaf, 0xc1, 0x9a, 0x16, 0xfd, 0xe9, 0x2d, 0x77, 0xcb, 0xe5,
    0x46, 0x41, 0x6b, 0x51, 0x64, 0x0c, 0xdd, 0xb9, 0x2a, 0xf9, 0x96, 0x53,
    0x4d, 0xfd, 0x81, 0xed, 0xb1, 0x7c, 0x44, 0x24, 0xcf, 0x1a, 0xc4, 0xd7,
    0x5a, 0xce, 0xeb]⟩
    "18041bd4665083001fba8c5411d2d748e8abbfdcdfd9218cb02b68a78e7d4c23"
  checkHash "NIST SHA-256 64 bytes" ⟨#[
    0x5a, 0x86, 0xb7, 0x37, 0xea, 0xea, 0x8e, 0xe9, 0x76, 0xa0, 0xa2, 0x4d,
    0xa6, 0x3e, 0x7e, 0xd7, 0xee, 0xfa, 0xd1, 0x8a, 0x10, 0x1c, 0x12, 0x11,
    0xe2, 0xb3, 0x65, 0x0c, 0x51, 0x87, 0xc2, 0xa8, 0xa6, 0x50, 0x54, 0x72,
    0x08, 0x25, 0x1f, 0x6d, 0x42, 0x37, 0xe6, 0x61, 0xc7, 0xbf, 0x4c, 0x77,
    0xf3, 0x35, 0x39, 0x03, 0x94, 0xc3, 0x7f, 0xa1, 0xa9, 0xf9, 0xbe, 0x83,
    0x6a, 0xc2, 0x85, 0x09]⟩
    "42e61e174fbb3897d6dd6cef3dd2802fe67b331953b06114a65c772859dfc1aa"
  checkHash "NIST SHA-256 163 bytes" ⟨#[
    0x45, 0x11, 0x01, 0x25, 0x0e, 0xc6, 0xf2, 0x66, 0x52, 0x24, 0x9d, 0x59,
    0xdc, 0x97, 0x4b, 0x73, 0x61, 0xd5, 0x71, 0xa8, 0x10, 0x1c, 0xdf, 0xd3,
    0x6a, 0xba, 0x3b, 0x58, 0x54, 0xd3, 0xae, 0x08, 0x6b, 0x5f, 0xdd, 0x45,
    0x97, 0x72, 0x1b, 0x66, 0xe3, 0xc0, 0xdc, 0x5d, 0x8c, 0x60, 0x6d, 0x96,
    0x57, 0xd0, 0xe3, 0x23, 0x28, 0x3a, 0x52, 0x17, 0xd1, 0xf5, 0x3f, 0x2f,
    0x28, 0x4f, 0x57, 0xb8, 0x5c, 0x8a, 0x61, 0xac, 0x89, 0x24, 0x71, 0x1f,
    0x89, 0x5c, 0x5e, 0xd9, 0x0e, 0xf1, 0x77, 0x45, 0xed, 0x2d, 0x72, 0x8a,
    0xbd, 0x22, 0xa5, 0xf7, 0xa1, 0x34, 0x79, 0xa4, 0x62, 0xd7, 0x1b, 0x56,
    0xc1, 0x9a, 0x74, 0xa4, 0x0b, 0x65, 0x5c, 0x58, 0xed, 0xfe, 0x0a, 0x18,
    0x8a, 0xd2, 0xcf, 0x46, 0xcb, 0xf3, 0x05, 0x24, 0xf6, 0x5d, 0x42, 0x3c,
    0x83, 0x7d, 0xd1, 0xff, 0x2b, 0xf4, 0x62, 0xac, 0x41, 0x98, 0x00, 0x73,
    0x45, 0xbb, 0x44, 0xdb, 0xb7, 0xb1, 0xc8, 0x61, 0x29, 0x8c, 0xdf, 0x61,
    0x98, 0x2a, 0x83, 0x3a, 0xfc, 0x72, 0x8f, 0xae, 0x1e, 0xda, 0x2f, 0x87,
    0xaa, 0x2c, 0x94, 0x80, 0x85, 0x8b, 0xec]⟩
    "3c593aa539fdcdae516cdf2f15000f6634185c88f505b39775fb9ab137a10aa2"
  -- Independent 65-byte vector (65 ASCII zero digits).
  checkHash "SHA-256 65 bytes" ⟨Array.replicate 65 0x30⟩
    "e531ef0f962409170917abf9de3287afec23dd1c42c9e1fea66c5feab99e8f7c"
  checkHash "SHA-256 abc" "abc".toUTF8
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  let twoBlocks := "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq".toUTF8
  checkHash "SHA-256 padding crosses block" twoBlocks
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
  -- Independent SHA-256 vectors with high-bit bytes in every word lane.
  for (size, expected) in [
      (55, "14f503abd5f96b9fd1c6f01fd453f08b23358b17631d5a7d8ad0203b701f055a"),
      (63, "ff50f8e2a19c463f596f4c69fa7421ef505e1dea5602fd517a62243b297de483"),
      (64, "c39e13bbb05726a3c0747d3ca54c27e3f86bc10a1d3754cd031bd1ca7256c8ed"),
      (119, "0f7b2e13e4bfc6c6ff690113666b5d32328d962a25d8d42a47733fd5a5e54d51"),
      (120, "68fe4f26b94bc04bcbc1bf163566dba1e1d732f4151514f9ffc0533eec6506a9")] do
    let message : ByteArray := ⟨(Array.range size).map fun i => (128 + i).toUInt8⟩
    checkHash s!"SHA-256 length {size}" message expected
  for size in [0, 31, 33, 64] do
    let malformed : ByteArray := ⟨Array.replicate size 0x30⟩
    check (Digest.ofBytes .source 0 malformed).isNone s!"accepted {size}-byte digest"
  for role in PayloadRole.all do
    let some original := digest role 0 payload
      | Concrete.CheckAnswer.fail (s!"SHA-256 refused role {repr role}")
    let some expected := Digest.ofBytes role 0 original.bytes
      | Concrete.CheckAnswer.fail (s!"digest parser refused role {repr role}")
    check (matchesDigest role 0 payload expected) s!"positive control failed in role {repr role}"
    check (!matchesDigest role 0 replacement expected) s!"byte substitution in role {repr role}"
    let some moved := Digest.ofBytes role 1 original.bytes
      | Concrete.CheckAnswer.fail ("slot substitution control constructed an invalid digest length")
    check (!matchesDigest role 1 payload moved) s!"slot substitution in role {repr role}"
    for other in PayloadRole.all do
      if other ≠ role then
        let some relabeled := Digest.ofBytes other 0 original.bytes
          | Concrete.CheckAnswer.fail ("role substitution control constructed an invalid digest length")
        check (!matchesDigest other 0 payload relabeled)
          s!"domain substitution from {repr role} to {repr other}"
    IO.println s!"{role.label}: {hex expected.bytes}"
