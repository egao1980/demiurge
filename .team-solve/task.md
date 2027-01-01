---
system: demiurge/space
test-system: demiurge/space/tests
brief: docs/SPACE-S4.md
---

# S4. Harnesses as plugins (egao1980/demiurge#47)

Implement [the S4 contract](../docs/SPACE-S4.md) in this checkout.
The core owns the harnesses. Keep the space runtime independent of
the core. Use public cl-stack interfaces for ACP, permissions, telemetry
and journaling. Preserve existing experts and test suites. Include the
real stdio path alongside the loopback tested in the contract.

The brief, this task and all tests are read-only. Report any impossible
case with evidence. The coordinator handles release version, demo
coordination, sealing, verification, GitHub and publication.

Read the workspace instructions first. Run every shell command from
the workspace root through `scripts/run_cmd.sh`. Use lisp-code source
tools and edit exclusively for Lisp and ASDF. Use one named lisp-image
connection for the live loop, recompile changed forms and rerun the
case there. Disconnect and check the process is gone before returning.
