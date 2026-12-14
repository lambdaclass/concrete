import Concrete.Native.Process

/-!
# Controls of the policy anchor both CLIs load against

`anchorDigest` accepts exactly the module `anchorModule` renders for the expected target and a
lowercase 64-digit hexadecimal digest, and returns that digest. The development CLI reads it from
the policy's store object (`loadFromStore`); the installed CLI compiles the same module in. Each
negative control changes one property of an accepted anchor.
-/

namespace ConcreteChecks.NativePolicyAnchor

open Concrete.NativePolicy

private def digest : String := "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

-- The rendered anchor is accepted and gives back its digest, for each target.
#guard (anchorDigest .x86Linux (anchorModule .x86Linux digest)).toOption == some digest
#guard (anchorDigest .armLinux (anchorModule .armLinux digest)).toOption == some digest
#guard (anchorDigest .armDarwin (anchorModule .armDarwin digest)).toOption == some digest

-- Another target's anchor is refused.
#guard (anchorDigest .x86Linux (anchorModule .armLinux digest)).toBool == false
-- A digest with an uppercase digit, one digit short, or one digit long is refused.
#guard (anchorDigest .x86Linux (anchorModule .x86Linux (digest.replace "a" "A"))).toBool == false
#guard (anchorDigest .x86Linux (anchorModule .x86Linux (digest.drop 1).toString)).toBool == false
#guard (anchorDigest .x86Linux (anchorModule .x86Linux (digest ++ "0"))).toBool == false
-- Trailing text after the module, or a missing final newline, is refused.
#guard (anchorDigest .x86Linux (anchorModule .x86Linux digest ++ "def x := 0\n")).toBool == false
#guard (anchorDigest .x86Linux (anchorModule .x86Linux digest |>.dropEnd 1).toString).toBool == false

end ConcreteChecks.NativePolicyAnchor
