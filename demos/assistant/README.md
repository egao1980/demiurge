# Demo: the assistant at the foot of the console

The owner of a space types what they want in their own words. The space is
[builds/space.toml](builds/space.toml), who may what is
[builds/rules/space.policy](builds/rules/space.policy), the script is
[script.lisp](script.lisp). What is shown is described in
[docs/ASSISTANT.md](../../docs/ASSISTANT.md).

- [assistant.mp4](assistant.mp4) is the film (under two minutes). Blue captions are what
  another agent did meanwhile.
- [demo-output.txt](demo-output.txt) has the same screens as text, from
  [run.lisp](run.lisp). Every run prints the same.

**The model is scripted**: `script.lisp` has its answers. No model is asked, and no key is
needed. Everything around the answers is real: what the model is shown, the rules, the gate, the
trial and the record.

The terminal is in memory: no window opens, and nobody's mouse or keyboard is used. Run it
from the repository root, on Windows with `cl-repo.cmd`, elsewhere with `cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/assistant/run.lisp --quit
```

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no window. Here
`demiurge` is the published one, 0.33.0 or later:

```powershell
cd demos/assistant
cl-repo.cmd ros run --load record.lisp --quit
```

What to look for:

1. **The line at the foot** is always there. Ctrl+G goes to it.
2. **An answer says what is behind it.** "On record: verdicts and incidents" are objects, and
   a click opens one. An answer that names nothing from the space says so.
3. **A change waits.** The assistant names a command, and the console says what that would do.
   It runs after "Do it", as "assistant for owner", and the history says it that way.
4. **What is for persons stays theirs.** The assistant names "This is wrong...", and nothing
   comes of it but the reason.
5. **A text in an item is data.** The plan asks the assistant for something. This model falls
   for it, and all that happens is a proposal the owner turns down.
6. **A yes is for what was shown.** claude changes the plan before the owner says yes. Nothing is
   written, and the proposal is shown again with what the plan says now.
7. **It is corrected, and learns.** An answer leaves out why. The owner says so, the assistant
   suggests a better prompt for itself, the trial asks the model with both prompts, and the
   owner puts the new one in force. Then the same question gets a better answer.
8. The prompt is an item, "how the assistant works", and can be withdrawn like any suggestion.
