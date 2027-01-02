# Demo: the console in a browser

The console of a served space in browsers, beside a terminal of the same person. Design and
what is refused: [docs/CONSOLE-WEB.md](../../docs/CONSOLE-WEB.md). The space and the service
are those of [../console-wire](../console-wire/README.md), the script is
[script.lisp](script.lisp).

- [console-web.mp4](console-web.mp4) is the film: the pages as they are, and the terminal
  beside them.
- [demo-output.txt](demo-output.txt) has the same as text, from [run.lisp](run.lisp).

Everything listens on 127.0.0.1. The browsers are headless and the terminal is in memory: no
window opens, and nobody's mouse or keyboard is used. It needs Chrome, Chromium or Edge. Run it
here, in this directory (on Windows with `cl-repo.cmd`); `demiurge` is the published one then,
0.48.0 or later:

```sh
cd demos/console-web
cl-repo ros run --load run.lisp --quit
cl-repo ros run --load record.lisp --quit     # films it, which needs ffmpeg
```

For your own space, in your browser:

```lisp
(asdf:load-system "demiurge/console/web")
(demiurge/console/web:run-web-console space "owner")
```

What to look for:

1. On this machine too the address says nothing before somebody signs in. The token of an agent,
   a wrong one and a member that is not there get the same answer.
2. It is the console of the terminal. The owner's terminal is on the same run: the form that
   opens in the browser is open there as well.
3. What an agent wrote looks like HTML, and is shown as what it is.
4. The Lisp console is not in a page, and the button says so.
5. Ada comes in with a pairing code. When it is taken back her open page goes by itself.
6. A page of another site, and a name that was bound to this machine, get a 403.
7. Off loopback `apps-in-clear` is signalled before anything listens.

[hand.lisp](hand.lisp) is the person at the browser. With it the scripts of
[../console](../console/README.md), [../console-drafts](../console-drafts/README.md) and
[../assistant](../assistant/README.md), written for a terminal, play in a page as they are:
`tests/console/web-scenario-test.lisp` does that and compares the two.
