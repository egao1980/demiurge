# Demo: the Lisp console

Ada works on slow builds and likes Lisp at hand. She opens a Lisp of her own under the
console and works on the space with it. The space is [builds/space.toml](builds/space.toml),
who may what is [builds/rules/space.policy](builds/rules/space.policy), the script is
[script.lisp](script.lisp). What is shown is described in
[docs/IMAGES.md](../../docs/IMAGES.md).

- [lisp-console.mp4](lisp-console.mp4) is the film (about a minute).
- [demo-output.txt](demo-output.txt) has the same screens as text, from
  [run.lisp](run.lisp). Every run prints the same.

It starts a second Lisp process, which is gone at the end: the script checks that. The
terminal is in memory: no window opens, and nobody's mouse or keyboard is used. Run it from
the repository root, on Windows with `cl-repo.cmd`, elsewhere with `cl-repo`. A REPL image
serves Slynk (`cl-repo install slynk`):

```powershell
cl-repo.cmd ros run --load demos/lisp-console/run.lisp --quit
```

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no window. Here
`demiurge` is the published one, 0.32.0 or later:

```powershell
cd demos/lisp-console
cl-repo.cmd ros run --load record.lisp --quit
```

What to look for:

1. **"Lisp"** (or Ctrl+L) shows and hides the pane. Nothing is started before the first form.
2. What she types runs in **an image of her own**. It is in the space as her: `*me*` is ada,
   and what she writes is in the history as hers.
3. What the image prints of the space are **the objects of the console**: a click on
   `timings` in an answer opens it. `(read-item)` then reads what is open.
4. She may not change the report. The write **stops in her image** with the words of the
   policy, and the restarts are buttons: try again, or go on with the value in the prompt.
5. An error is hers alone. The space goes on.
6. **"Use the instance..." is refused**: no rule names her. By default no rule names anybody.
7. The owner is named in this space. Then the pane says so in capitals for as long as it is
   on, and **every form is in the journal before it runs**: "What happened" tells it.
