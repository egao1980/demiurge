# Demo: `[serve]`, and the corporate profile as its own system

An expert is served as its `expert.toml` says. Then somebody asks for the corporate
profile in an image that does not have it, loads the system the condition names, is
refused what `[profile.corporate]` cannot give, and logs in to an expert made from
`expert.toml`. The work is [run.lisp](run.lisp) and [login.lisp](login.lisp).

The issuer, the directory and the people are made up and live in this process. No
identity provider, no Postgres, no credentials: the two keys are random and made for
the run. The server listens on 127.0.0.1 on a random port.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. It loads the systems first and prints nothing while it does, which takes
some minutes the first time.

```sh
cl-repo ros run --load demos/corporate/run.lisp --quit
```

The transcript goes to standard output; [demo-output.txt](demo-output.txt) is a
captured run, and every run prints the same.

What to look for:

1. Host, port and transport come from `[serve]`, and the server answers.
2. `improve.schedule` is refused, for nothing would run it. `host = "0.0.0.0"` in the
   file is refused just as `--host 0.0.0.0` is.
3. `kind = "corporate"` without `demiurge/corporate`: the condition `missing-system`
   names the system. The OAuth, JWT and LDAP libraries are not in the image.
4. A handler loads the named system and takes the restart `retry`. The profile still
   refuses a weak session secret.
5. `[profile.corporate]` gives everything it says or is refused: a typing mistake, no
   role grants, a directory nothing here opens, a database that does not answer. The
   password in the DSN is not repeated. The keyword `:corporate` without a configuration
   is refused too, and so is `make-corporate-profile` in Lisp for the same reasons. Every
   tool for a role is a grant with a name, `:all`.
6. The app of an expert made from `expert.toml` asks for a login. A callback with a state
   nobody was given is refused, and so is alice when the issuer says she is of another
   tenant, or says no tenant.
7. The group in the directory gives alice the role `reader`: one operation runs, the
   other is `capability-denied`. Mallory is not in the directory: the role the issuer
   claims for her does not count.
