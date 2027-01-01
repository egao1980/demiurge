# One reviewer, two harnesses

The reviewer reads the same plan and receives the same question twice. The
first turn uses the native AI agent. The second launches a real
`cl-stack-code/acp` child over stdio. Both models are local echo providers.
Their replies show exactly what reached each model.

Use SBCL through Roswell and `cl-repo`. Put a checkout of `cl-stack-code`
beside this repository, at `../cl-stack-code`. Sync both projects first so
their dependencies are installed. Neither model needs a network connection
or credentials.

From the Demiurge repository root, run

```sh
cl-repo run --quiet -- ros +Q run --load demos/harness/run.lisp --quit
```

[The captured output](demo-output.txt) shows the projected plan followed by
the question in both replies. After closing and reopening the space, the
demo checks for two successful turns. A missing update, lost context or
missing receipt fails the run.

[run.lisp](run.lisp) copies the space manifest and policy into a fresh
temporary directory. [child.lisp](child.lisp) starts the ACP server with
temporary configuration and session storage. Both directories are removed
on exit. The child reserves stdout for ACP, so build messages go to stderr.
