# Demo: the console of a space

A person at a terminal and an agent work on one space: why is the build slow?
The space is [incident/space.toml](incident/space.toml), the script is
[script.lisp](script.lisp). What is shown is described in
[docs/CONSOLE-PEOPLE.md](../../docs/CONSOLE-PEOPLE.md) and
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
window. Here `demiurge` is the published one, 0.31.0 or later:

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

1. **Home** answers three questions: what needs you, what happened, what is here.
   Each item says in words where it comes from: written, worked out, from rules,
   concluded and not checked.
2. **Nobody types Lisp.** "Change..." opens a form with the columns of the item:
   a row to add, rows to take out. "This is wrong..." asks what is wrong and
   what should be there.
3. "How do we know?" walks down to what somebody wrote, with the rule and the
   facts where rules gave it. "What is it for?" walks up. The names in the
   sentences are objects: a click opens one, or fills what "Conclude..." waits
   for. The agent names the same ones in its commands.
4. The agent acts as its own member. What it may not change is refused with who
   may: "claude may not change report. owner may." Where the policy asks, the
   request is on top of Home with Allow and Refuse, and the agent cannot answer.
5. New timings come from elsewhere; what rested on the old ones is out of date.
6. A conclusion that is wrong leaves, and the correction stays: what was said,
   by whom, and what is wrong with it.
7. "Exact terms" shows the program's own words and the values as data.
   History has everything that happened.
8. Who is no member gets `not-a-member`; the restart `use-value` takes another
   name.
