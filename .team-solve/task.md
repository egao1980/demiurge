---
system: demiurge/space
test-system: demiurge/space/tests
brief: docs/SPACE-S1.md
---

# Space runtime, slice S1 (egao1980/demiurge#44)

## What to build

Everything in [docs/SPACE-S1.md](../docs/SPACE-S1.md), so that the tests of
`demiurge/space/tests` (`tests/space/`) pass:

1. System `demiurge/space` (`src/space/`, package `demiurge/space`): manifest
   (`load-space`, readers, checks), registry (`find-space`, `list-spaces`),
   `open-space` / `close-space` / `run-space`, the journaled board,
   `space-read` / `space-write` / `section-author`, the gate (`space-request`,
   `require-space-permission`, `accept-policy`), the conditions and restarts,
   `start-expert` / `stop-expert`, `make-anonymous-space`, `board-space`.
   `src/space/package.lisp` is a stub with the exports: fill the system in
   around it. Adding an export is allowed; removing or renaming one is not.
   `demiurge/space` must not depend on the core `demiurge`.
2. In the core `demiurge`: the `start-expert` / `stop-expert` methods for kind
   `:agent`; an expert in a named space is offered only the tools the gate
   permits; `run-expert` on a bare domain runs in an anonymous one-member space.
3. In `demiurge/bundle`: `tool-grants` of an expert.toml knowledge source
   restrict the tools it is offered.
4. Bump the version to 0.5.0 in every defsystem of `demiurge.asd` that carries
   one.

## Read-only

`tests/` (every file), this file, and `docs/SPACE-S1.md`. Do not edit them, do
not delete or skip an assertion. A test you believe cannot pass: stop and report
it with the evidence.

## Rules

- Locked decisions: section 8 of the brief. "Not in S1" (section 9) stays out.
  Do not move, rename or restructure `src/profile-corporate.lisp`. Do not start
  S2, S4 or S5. No dependency on `blackboard-protocol:update-sections` or on the
  section-write interceptor (blackboard-protocol#35).
- Existing tests stay green: `cl-repo.cmd test --system demiurge` gives the same
  result as before the change. On the Windows workstation the baseline is 195
  tests, 194 passed, 1 failed (`research-tree-jail-rejects-dotdot`,
  `"/etc/passwd"` is not an absolute path there); that one is not yours.
  Existing test files and demos are not edited.
- Rules and precedence go through `policy-protocol` / `logic-protocol`
  (`.lisp-workspace/rules/rules-and-logic.md`). No hand-written rule table, no
  precedence code.
- Public interface only: no `pkg::internal`, no `find-symbol`, in code and in
  tests. Something another cl-stack system does not export is not worked
  around: report it as "needs in <repo>: <what>".
- Own stack first: TOML `toml-protocol`, checks `schema-protocol`, journal
  `blackboard-journal` on `task-backend-sql` (SQLite). No new third-party
  dependency.
- Errors are conditions with restarts (skill `cl-stack-conditions`).

## Machine and tools (Windows workstation)

- Shell is PowerShell, never Git Bash. Every shell command goes through the
  wrapper: `pwsh D:\work\cl-workspace\scripts\run_cmd.ps1 -- <command>`; for git
  `pwsh D:\work\cl-workspace\scripts\run_cmd.ps1 -C <repo> -- git ...`. It
  prints a tail; read the log it names with the file reader.
- `cl-repo` is `cl-repo.cmd`. Verdict: `cl-repo.cmd sync`, then
  `cl-repo.cmd test --system demiurge/space`.
- Lisp source (`.lisp`, `.asd`): read, search and edit only with the `lisp-code`
  MCP tools (`source-find-*`, `source-outline`, `source-read`, `edit`). No
  generic grep, editor or shell text tool on Lisp source. Batch changes in one
  `edit` call.
- One live image, one named `lisp-image` connection passed on every call: load
  the checkout, reproduce one case, edit, `repl-compile` the changed forms, run
  that case again. No temporary driver scripts, no new process per change. The
  plain image has no cl-repo registry: push the directory of each entry of
  `cl-repo.lock`
  (`C:/Users/<user>/.local/share/cl-repository/systems/<name>/<version>/`) and
  the checkout onto `asdf:*central-registry*`.
- Scratch files only in the session scratch directory, in a folder named after
  this repo and run. No allocation above 1 GB. Stop only processes you started;
  disconnect your image before you return.
- No push, no posts to GitHub or collab, no new issues: the coordinator does
  those.
