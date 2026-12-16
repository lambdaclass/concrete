### The spawn audit's dispatch-removal control no longer rebuilds the compiler (ISS-0194)

`audit-spawn Main --controls` (gate 9) had to show that the audit rejects a CLI whose authorized
process start is removed. It did so by copying the tree and building the whole CLI again, which grew
with the compiler until the macOS runner exceeded the step's 600 s bound, and once its 1200 s retry.

- The control now compiles only the altered `Concrete/Native/Process.lean`, under its recorded
  setup, and imports the audited `Main` closure with that one module's artifacts replaced. It runs in
  its own process, checks by a marker declaration that the altered module was the one loaded, and
  requires the failure `compiled CLI does not reach its authorized dispatch`.
- The audit and the control call the same function, `auditGraph`: executable root, startup roots,
  dispatch worker, walks, coverage and inventory. The other controls and all messages are unchanged.
- The importers were compiled against the original module. The walk resolves references by name, so
  they reach the altered body. A copy of the original body inlined into an importer and reachable
  from the startup roots or `main` would be refused as an unauthorized process creation, another
  message, so it would fail the control.
- The control no longer builds and links an altered executable, and no longer runs plain
  `audit-spawn Main` on one, so nothing tests that the command turns a coverage failure into a nonzero
  exit. It tests the graph check; the link checks run on the production executable and keep their own
  controls.

Time of `audit-spawn Main --controls`, one run each on a shared x86_64-linux machine
(`LEAN_NUM_THREADS=4`):

| Phase | Before | After |
|---|---|---|
| Driver environment controls | 0.3 s | 0.4 s |
| Artifact verification, import, link check and its controls; graph check and audit record | 9.2 s | 9.9 s |
| Probe, startup and missing-main controls | 5.2 s | 5.6 s |
| Same-module controls | 0.6 s | 0.6 s |
| Dispatch-removal control | 174.2 s | 0.9 s |
| Total | 189.9 s | 17.5 s |

The macOS runner has not been timed with this change. Its logs give only whole-step times: more than
600 s in five of seven passing runs, more than 1200 s in the ejected one. The remaining 17.5 s would have
to run 17 times slower there to reach half the bound, so the controls stay in the same step and the
bound is unchanged.

In a copy of the tree, the control failed when the coverage check was removed from `auditGraph`, when
the altered module was not substituted, and when the process start was left in place.
