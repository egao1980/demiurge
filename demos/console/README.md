# Demo: the console of a space

A person at a terminal and an agent work on one space: why is the build slow?
The space is [incident/space.toml](incident/space.toml), the script is
[script.lisp](script.lisp). What is shown is described in
[docs/SPACE-S6.md](../../docs/SPACE-S6.md). No model is configured: the script
has the agent's words.

- [console.mp4](console.mp4) is the film (one minute). Amber captions are steps
  of the person, blue ones of the agent, with what the agent was told.
- [demo-output.txt](demo-output.txt) has the same screens as text, from
  [run.lisp](run.lisp). Every run prints the same.

The terminal is in memory: no window opens, and nobody's mouse or keyboard is
used. Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere
with `cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/console/run.lisp --quit
```

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no
window. Here `demiurge` is the published one, 0.17.0 or later:

```powershell
cd demos/console
cl-repo.cmd ros run --load record.lisp --quit
```

For your own space, in your terminal:

```lisp
(asdf:load-system "demiurge/console/terminal")
(demiurge/console/terminal:run-terminal-console space "owner")
```

What to look for:

1. Four origins, four marks: entered, computed, derived, asserted.
2. **Entries are objects.** "How?" with nothing chosen waits for an entry, and a
   click fills it in. So does "Conclude..." with two clicks; a form asks for the
   rest. The names in an answer are the same objects, and the agent names them in
   its commands.
3. "How?" walks down to what somebody entered, with the rule and the facts of a
   derived entry. "Why?" walks up: who watches it and what rests on it.
4. The agent acts as its own member: the gate refuses what it may not write,
   though the person at the console may. Where the policy asks, the person
   answers, and the agent cannot.
5. New timings come from elsewhere and show up; what rested on the old ones is
   marked stale.
6. A rejected conclusion leaves the board. The case stays: what was said, by
   whom, from what, and what is wrong with it.
7. Who is no member gets `not-a-member`; the restart `use-value` takes another
   name.
