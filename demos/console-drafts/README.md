# Demo: drafts in the console

Two agents want the release builds to run on other days. Each works in a draft, a copy of the
space, and the owner decides in the console. Then the owner opens a draft of their own, works in it
and says that it is ready, and throws another one away. The space is [week/space.toml](week/space.toml), who
may what is [week/rules/space.policy](week/rules/space.policy), the script is
[script.lisp](script.lisp). What is shown is described in
[docs/DRAFTS.md](../../docs/DRAFTS.md), sections 9, 19 and 21. No model is configured: the script has
the agents' words. How agents do it from elsewhere, over the tool `space`, is
[demos/drafts](../drafts/README.md).

- [drafts.mp4](drafts.mp4) is the film (two and a half minutes). Amber captions are steps of the
  owner, blue ones what an agent did.
- [demo-output.txt](demo-output.txt) has the same screens as text, from [run.lisp](run.lisp).
  Every run prints the same.

The terminal is in memory: no window opens, and nobody's mouse or keyboard is used. Run it from
the repository root, on Windows with `cl-repo.cmd`, elsewhere with `cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/console-drafts/run.lisp --quit
```

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no window. Here
`demiurge` is the published one, 0.45.0 or later:

```powershell
cd demos/console-drafts
cl-repo.cmd ros run --load record.lisp --quit
```

What to look for:

1. **Nothing changes here** while an agent works in its draft. A call that reaches outside is
   refused and noted.
2. **Three things are told apart**: what would change, with the whole new value; what would follow,
   which a helper works out; and what was only intended, with the words that accepting runs none of
   it. The buttons are at the end, after all of it.
3. **Sent back.** "Ask for changes..." takes a sentence. It stays with the draft, so who looks again
   sees what they asked for.
4. **Side by side**, with what is here now. Each is accepted from its own page, where all of it is
   to be read.
5. **The click is for what was on the screen.** The agent writes in the draft just before the owner
   clicks on Accept. Nothing is accepted, and the draft is shown again.
6. **Accepted** is one change of the space. The items say who wrote them and who accepted that.
7. **The other draft is behind**: it began from what is not true any more. There is no Accept, and
   the words say why. Bringing it up to date asks whose value holds, and nothing is done before
   somebody says so. The owner turns it down instead.
8. **A draft of one's own.** "Open a draft..." asks what it is for. The page says what can be changed
   in it. The form and the page of an item say that they are about the draft, and the item in the space
   says that it is the space.
9. **Ready.** The helper worked out what would follow, in the draft only. "Say it is ready..." takes a
   sentence, and the draft is on the Home of who may accept it.
10. **Thrown away.** The console asks once, and says what is lost.
