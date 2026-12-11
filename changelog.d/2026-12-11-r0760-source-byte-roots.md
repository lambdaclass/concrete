### Slice 0 roots over the bytes `concrete build` reads, and front-end fuzzing (R-0760)

`Concrete.Driver.bytes_refines` and `Concrete.Driver.bytes_realizes_llvm` restate the driver theorems
(`run_refines`, `run_realizes_llvm`) with the bytes one slice-0 `concrete build` reads as their
input (`Concrete.Driver.BuildBytes`: the `SOURCE` argument, the root `Concrete.toml` or its absence,
and the source file). Their only hypothesis is the success of the run on those bytes
(`BuildBytes.run`); path admission (`SourcePath.parse`, which refuses every non-ASCII byte and so
ill-formed UTF-8), the manifest's resolution (`Driver.Project.resolve`) and loading the file as the
single-file project are inside the proof (`BuildBytes.run_ok`), and the conclusion names the
admitted path, the resolution (which fixes the profile's SSA work limit) and the project of that
path and the file's bytes. `BuildBytes.load_eq_cli` and `BuildBytes.run_checked` state that the
load is the CLI's three pure steps and that the run on the checked route is `Driver.build`. The
fixed statements are `Concrete.Premises.Slice0BytesToLCB` and `Slice0BytesLLVMRealizes`; both
theorems are headline theorems of the trusted-base golden. That the CLI's three reads return the
files' contents stays outside the Lean model.

`ConcreteChecks/StageInterfaces/Slice0Bytes.lean` applies the byte root to the production fixture
`tests/slice0/answer.con` (kernel-evaluated load and run, parser from the certified sparse engine) on
both routes: every terminating LCB execution returns 42. Controls change one byte sequence each:
the last digit (the guarantee becomes 43), an overlong encoding in a comment (refused by the
lexer's decoder under `Lexed@2`), a non-ASCII path byte (refused by path admission's `nonAscii`
rule) and an unsupported manifest pin (refused at the pin).

`scripts/checks/compiler/frontend_fuzz.lean` is a seeded, bounded, Lean-only fuzz campaign in the
`gates` shard of `tests.sh`. It compares the registered front end with the kernel-evaluable one
(sparse parser) on both routes, the compiler's Memory outcome with the source semantics on accepted
inputs, path admission with the specification's independent path rules, and, for refused inputs,
the native `concrete` executable's exit code and stderr with the rendered refusal. A planted
acceptance of overlong UTF-8 must be caught, and only on overlong inputs. It is a test, not a proof.
