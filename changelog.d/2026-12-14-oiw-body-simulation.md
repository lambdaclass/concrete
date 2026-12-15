### O-IW at the checked image: confinement after the return and the body simulation

R-0754 milestone 3, part A, round 4 (plan steps 4c and 5).
`Concrete.NativeImage.Arm64Confine.confineCheck` is an abstract interpreter over an image's code
that runs from the state the reference run's first body return reaches. It tracks the program
counter, the stack pointer, a known link register, known stack slots and the stack ranges stored
since the return. The kernel evaluates its closure check. `confineCheck_sound`: when the check
accepts the return state `q`, with the code read from a memory whose executable words are `q`'s, no
running state that an execution reaches from a state related to `q` has its program counter in the
body's extent. `ReturnCheck.returnsCheck` runs it, so
`returnsCheck_sound` states with no premise that every return from the body into the call site, in
every execution of every launch Linux admits for the image, returns the check's word.
`ReturnCheck.simulateCheck` compares that word with the word the registered LCB body returns under
a fuelled run of `Source.step` (`bodyWord`); `simulateCheck_sound` gives `Arm64Claim.ReturnsSimulate`.
`imageReturnWords` now takes the two checks' acceptance instead of the simulation premise.
`ReturnCheckControls` proves `Arm64Claim.ImageReturnWords` for the committed `answer` and `trap` LCB
images under the registered policy. It refuses each image against the other source's body
(`answer_trapBody_refused`, `trap_answerBody_refused`). `returnsCheck`
also refuses an image whose `main` has a branch into the body after the call; of that check's
parts, only the confinement check refuses it (`reentry_unconfined`). The
image-validated receipt checker runs both checks from plan step 6 on
(`2026-12-14-oiw-route.md`).
