# Demo: one served space, several terminals

Two people and an agent look at one space from terminals that know it only through a
WebSocket: the console of [docs/SPACE-S6.md](../../docs/SPACE-S6.md#over-the-wire) over
`ui-wire`. The wire decides who each of them is. The space is
[incident/space.toml](incident/space.toml), the script is [script.lisp](script.lisp).

- [console-wire.mp4](console-wire.mp4) is the film, two terminals side by side.
- [demo-output.txt](demo-output.txt) has the same screens as text, from
  [run.lisp](run.lisp).

Everything listens on 127.0.0.1. The terminals are in memory: no window opens, and nobody's
mouse or keyboard is used. Run it from the repository root (on Windows with `cl-repo.cmd`):

```sh
cl-repo ros run --load demos/console-wire/run.lisp --quit
```

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no window.
Here `demiurge` is the published one, 0.31.0 or later:

```sh
cd demos/console-wire
cl-repo ros run --load record.lisp --quit
```

The script has its terminals in the same Lisp as the service. In a Lisp of its own a terminal
has to load `demiurge/console` too, until egao1980/ui-wire#50 is done: see
[docs/SPACE-S6.md](../../docs/SPACE-S6.md#over-the-wire).

What to look for:

1. The `[[app]]` entry of the manifest names the program. The owner's terminal attaches with
   a token of `serve-spaces`.
2. Ada is paired by a code. Her view claims to be the owner, and she is ada all the same.
   The item `customer` is not hidden on her screen: it is never sent.
3. Each member has a run. Ada's open item and her form are hers; the owner's two terminals show the same.
4. What a member may change is for the policy of the space, as over MCP. A refusal
   says who may.
5. Who is not let in is told one thing, whatever was wrong, so nobody can find out which
   members there are.
6. A pairing that is taken back ends the terminal at once.
7. Agents are out until the host says `:agent-access`. Then claude types commands, and
   cannot answer the request that its own command made: it is on the owner's Home.
8. Off loopback the tokens would be readable. `apps-in-clear` is signalled before anything
   listens; the restart `continue` is for a proxy with TLS, or a network you trust.
