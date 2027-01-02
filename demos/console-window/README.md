# Demo: the console in a window of its own

`run-window-console` shows the console in a window with the web engine of the system: WebView2,
WKWebView or WebKitGTK. What is in it is the page of [../console-web](../console-web/README.md).
See [docs/CONSOLE-WEB.md](../../docs/CONSOLE-WEB.md#6-use).

- [console-window.mp4](console-window.mp4) is the film, on Linux with WebKitGTK.
- [demo-output.txt](demo-output.txt) has what was done, and what the console said.

Both come from [record.lisp](record.lisp), which the workflow `window` runs on a display that
nobody sees (Xvfb). It refuses to run elsewhere: it would open a window on your desktop, and the
pictures are those of the window. WKWebView gives none yet (egao1980/cl-stack-webview#2).

At your machine:

```lisp
(asdf:load-system "demiurge/console/window")
(demiurge/console/window:run-window-console space "owner")
```
