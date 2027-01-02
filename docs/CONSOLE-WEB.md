# The console in a browser

Queue item: egao1980/demiurge#223. The program is the one of
[CONSOLE-PEOPLE.md](CONSOLE-PEOPLE.md): the same commands, rules, words, forms,
assistant and drafts. Only the view is another. Who may come in over a network is
[SPACE-S6.md, Over the wire](SPACE-S6.md#over-the-wire), and holds here too.

---

## 1. Refused, first

A browser has other pages open, keeps addresses, and runs what it is given. Each line
is a test.

| # | What | Answer |
|---|---|---|
| 1 | a request without a login, on loopback too | the sign-in page, or 403 for anything but the page. Nothing of the space |
| 2 | a wrong token, the token of another member, no such member, app or space, an agent's token | the same page with the same sentence, and the same status |
| 3 | a token in the address | not looked at. The sign-in form sends it in the body |
| 4 | the address of a console on this machine, used a second time | 403, and the session ends |
| 5 | a request that names another host (DNS rebinding) | 403, whatever it asks for |
| 6 | a request or a WebSocket from a page of another origin | 403, also with the cookie |
| 7 | the session id of ada at the address of owner | the sign-in page |
| 8 | a session id after signing out, after its end, or after its pairing was taken back | the sign-in page. A page that is open gets nothing more |
| 9 | an agent signs in with its token | as line 2: a page is for persons |
| 10 | a write the gate refuses, from a page | the sentence the terminal shows. Nothing is written |
| 11 | HTML, a script, a `javascript:` address or control characters in what people, agents and models wrote | shown as text, never run |
| 12 | the Lisp console | refused with a sentence, whatever the policy says |
| 13 | what an open page asks for after its console was closed | 410. It begins no new console, and is not taken for the one that came after |
| 14 | an address that is not loopback, without TLS | `apps-in-clear`, before anything is bound |

---

## 2. Which path a served space takes

**The page is served by `ui-backend-webview`, in the run the member has already.**
The other way was a view end in the browser over `ui-wire`, as `ui-flutter` is one.

| | `ui-backend-webview` on the server | a view end over `ui-wire` |
|---|---|---|
| draws tables, tabs, split panes, forms, menus, palettes | yes, tested in a browser | `dom-view.js` draws none of these ([ui-wire#49](https://github.com/egao1980/ui-wire/issues/49)) |
| what the browser gets | HTML that the server escaped | the tree, and a program in JavaScript that draws it |
| where the login is kept | a cookie no script can read | the memory of the page: a reload signs in again |
| what is new | a mount in a server with a login | a second renderer |

It is the smaller one. What it costs: the server renders HTML for each commit of a run
that may have a page, and two pages of one member are one view of the run, so they
share the tab and the open item, as two terminals do.

**Open, for the owner.** If a page should work through a lost link for long, or beside
other views with a tab of its own, the way over `ui-wire` is the better one. Nothing
here stands in its way: the login, the addresses and the checks would stay.

---

## 3. One member, one run

- The address names the member, the login proves it: `/apps/<space>/<app>/<member>`,
  the same address a terminal dials. A browser gets a page there, a WebSocket the wire.
- A page is the display of the run. What is done on it is done by the member of that
  run, and by nobody else. Terminals of the same member are on the same run.
- So a second tab, a reload and a stolen session id are that member, at that address,
  until the session ends. None of them can name another member.
- Closing the console (`:close`) ends the run. A page that was open then does not begin
  another; opening the address does.

## 4. The login

- The sign-in page has one field. It takes a token of `serve-spaces`, or a pairing code
  (`pair-member`).
- What is right is answered with a cookie: 32 random bytes, `HttpOnly`,
  `SameSite=Strict`, good at this address only, `Secure` when the browser came over https.
  The token is not in it.
- A session ends after twelve hours (`:session-life`), by signing out (`/leave`), and with
  the service. One that came by a pairing ends with `unpair-member` too. A page that is
  open then gets nothing more, and shows the sign-in page a few seconds later.
- `Referrer-Policy: same-origin` and `Cache-Control: no-store` are on every page.
  `no-referrer` would also take away the `Origin` by which a form is known to be ours.

## 5. What a page may do

Scripts, styles, requests and forms from and to this server only. No inline script, no
`eval`, and no other page may show it in a frame. Every request is looked at for its
`Host` and its `Origin`, those that only read too.

## 6. Use

**On this machine**, beside `run-terminal-console`:

```lisp
(asdf:load-system "demiurge/console/web")
(demiurge/console/web:run-web-console space "owner")       ; opens the browser
(demiurge/console/web:run-web-app space "console" "owner") ; an [[app]] of the manifest
```

In a window of its own, with the web engine of the system (WebView2, WKWebView, WebKitGTK):

```lisp
(asdf:load-system "demiurge/console/window")
(demiurge/console/window:run-window-console space "owner")
```

The window is a process of its own, and closing it ends the console. Where there is no display
or no engine, `ui-backend-webview:webview-mode-unavailable` is signalled, and its restart
`use-browser` goes on in the browser. Tested on Linux, under a display that nobody sees. On
macOS the system was loaded and no window opened, on Windows it was not tried: a test would
open one on somebody's desktop.

The address of `run-web-console` lets one browser in, once, within 120 seconds. `:open nil` opens nothing, a
function gets the address instead.

**A served space**, for the members of it who are persons:

```lisp
(asdf:load-system "demiurge/console/wire")
(defvar *apps* (demiurge/console/wire:make-app-wire :port 8081 :web t))
(demiurge/serve:serve-spaces space :port 8080 :tokens '(("<token 1>" . "owner")) :wires (list *apps*))
(demiurge/console/wire:app-page-url *apps* space "owner")
;; => "http://127.0.0.1:8081/apps/incident/console/owner"
```

Off loopback: TLS in a proxy, its public name in `:hosts`, and `Host` and `Origin` passed on
as they came. Without that `apps-in-clear` says so before anything is bound.

**Which view.**

| | Terminal | Browser |
|---|---|---|
| over ssh, or beside an editor | yes | |
| long texts, tables, what a draft changes | cut to the cells | whole, and it scrolls |
| the Lisp console | yes, where the policy lets you | no |
| an agent of its own | `:agent-access` | never |
| somebody who installs nothing | | yes |

With `:web t` the terminals of a person have no Lisp console either: they are on the run
that the page shows.

## 7. Tested

`tests/console/web-test.lisp` has the table of section 1, with a client that says what a
browser would say and what none would. `tests/console/web-scenario-test.lisp` plays the
scripts of `demos/console`, `demos/console-drafts` and `demos/assistant` twice, at a terminal
and in a headless Chrome, Chromium or Edge. Every step is the same, the space has the same in
it at the end, and every text, heading and button of the program is on the page. No window
opens. Without a browser these are skipped; in CI on Windows and macOS, and with
`DEMIURGE_BROWSER_TESTS=1`, that is an error. On Linux the job `web` runs them.

Demos with a film: [demos/console-web](../demos/console-web/README.md) and, in a window,
[demos/console-window](../demos/console-window/README.md).

## 8. Not here

- Somebody who looks at the window on Windows and macOS.
- The Lisp console in a page, and what would have to hold for it.
- What reads better in a page than in cells: sentences with objects in them, the difference
  of a draft in colour, a suggestion beside its trial.
- A sign-in through the company's OpenID Connect, as `demiurge/corporate` has it for experts.
- A text with a NUL in it stops every console of the space, in the terminal too:
  [sql-protocol#41](https://github.com/egao1980/sql-protocol/issues/41).
