# Spaces, slice S7: collab records as sections

Issue [#50](https://github.com/egao1980/demiurge/issues/50), design
[SPACES.md](SPACES.md) section 8, step B, base [SPACE-S3.md](SPACE-S3.md). Since
demiurge 0.18.0. Systems `demiurge/collab` (the store, the import) and
`demiurge/collab-server` (a program that serves one such space).

In S3 the records are in an SQL store and sections show them. Here they are the
sections, and the journal of the space is what makes them last.

```lisp
(let* ((space (space:open-space (space:load-space #p"spaces/lanes/")))
       (store (collab:make-space-store space))
       (mount (collab:mount-collab space store)))
  (serve:serve-spaces space :port 8080 :tokens '(("<token>" . "claude-win"))
                            :tools (list (collab:collab-tool mount))))
```

Demo with its transcript: [demos/collab-server](../demos/collab-server/README.md).

## 1. The store

- `(make-space-store space &key writer clock lease)` → a `space-store`, a
  `collab-protocol` store. The space is open. It starts with the records that are
  on the board.
- It is a `collab-protocol:memory-store`: that has the rules of every op and
  answers from memory. What an op changed comes to `commit-records`
  (collab-protocol 0.6.0), and the store writes it as **one update of the board**,
  so one event of the journal. All of an op is there or nothing of it: a write
  that the journal or the gate refuses undoes the op, and the caller gets the
  condition.
- `take-task` and `reserve-version` give a task or a version to one caller: one
  process has the board, and the store has one lock.
- `wait-messages` waits on a condition variable of the store. It holds no lock of
  the board and no place on the agenda.
- **One store for a board.** A second one signals `space-store-error`. After the
  space was closed the old store signals `space-not-open`; make a new one.
- Do not call the store inside `update-sections` or a section-write interceptor.

## 2. The sections

One section for each record, in the namespace of the writer, the member `collab`:

| Section | Record |
|---|---|
| `member.collab/message/12`, `member.collab/task/7` | by its number |
| `member.collab/lane/fix-42`, `member.collab/lane/fix-42/egao1980%2f;r1#5` | a lane without an item, and one with |
| `member.collab/reservation/r1/0.2.0`, `member.collab/published/r1/0.1.0` | |
| `member.collab/host/mac`, `member.collab/reader/fix-42/mac`, `member.collab/readings/12` | |
| `member.collab/counter/message`, `member.collab/counter/task` | the last number given out |

- The value is the row `(kind key value)` of `collab-protocol:store-records`,
  where each is described.
- In a name `/`, `%`, upper-case letters and what is not ASCII are `%hex;`, so two
  lanes never share a section.
- They are not declared in the manifest. The policy of every space lets only the
  member `collab` write in its namespace, the owner included. Who reads them is up
  to the operator rules.
- One section for each record, and not one for each table: a journal event holds
  the whole new value of a section, so a table would be written again for each
  message.
- The five sections of S3 (`collab/board` and the others) stay, for experts and
  apps. `mount-collab` writes them after the op, as a second update. A crash
  between the two leaves them old until the next op or `mount-collab`.

## 3. What the manifest needs

What [SPACE-S3.md](SPACE-S3.md) section 4 says, and a rule that lets the writer
write its records:

```lisp
(permit :id records :action write :resource "member.collab/*" :when (role collab))
```

## 4. Import

- `(import-collab-records space records &key writer)` → how many. `records` is
  another store, or the rows `store-records` gave for it. An SQL store needs
  collab-backend-sql 0.5.0.
- Cursors, task ids and read marks are kept: a lane gets no message a second time,
  and a deleted number is not used again.
- Once, into a space without records, as one update. It reads the other store and
  changes nothing there.

## 5. The server

`demiurge/collab-server` is an instance with one space, as a program:

```sh
demiurge-collab import collab.sqlite --state-dir DIR
demiurge-collab serve --state-dir DIR --port 7392
demiurge-collab call who --url http://127.0.0.1:7392/mcp
demiurge-collab stop --state-dir DIR
```

- Options and `call` are those of `collab-mcp`. A client needs the URL only.
- `DIR/space/` is made at the first start, with a `space.toml` and a
  `space.policy` that are the owner's to change after that. They let the member
  `local` call every op, as `collab-mcp` does.
- **One process for a state directory.** A lock that ends with the process, also
  when it is killed: `state-directory-in-use`, for `import` too.
- It listens on 127.0.0.1. `--host ADDR` adds an address on the same port, and
  **needs `--token-file`**: without tokens a space is served on loopback only
  ([S2](SPACE-S2.md), section 1). Here it differs from `collab-mcp`, which serves
  a LAN without a token. Each principal in the file is a `[[member]]`.
- It puts a snapshot in place of the journal at each start and once a day
  (`compact-journal`). The records stay. The history of the sections goes, so
  `history` of the tool `space` starts at the last snapshot.
- `GET /health` answers `demiurge <version>`.
- From Lisp: `start-collab-server`, `stop-collab-server`, `import-collab-file`,
  `compact-journal`, `main`.

`serve:serve-spaces` has the argument `:hosts` for this: more addresses on one
port.

## 6. Measured

Mac (M-series, SBCL 2.6.10), messages of 300 characters: 1.4 ms for an op of the
store, 4 ms with the sections of S3. An op adds about 1 KB to the journal, and 24 KB
with those, which hold 50 messages each time: that is why the server compacts.
Import of 1242 records 0.4 s. Open after 1400 ops 160 ms, compacted 20 ms.

## 7. Not in S7

- Moving the shared server of a workspace over: its owner decides. On a LAN that
  includes tokens for the clients.
- What a task needs as a Datalog rule in place of plain equality: since [S10](SPACE-S10.md).
- A command that serves any space by name: #82.

## 8. Tests

`demiurge/collab/tests`: the `collab-protocol` conformance suite on a store that a
space shows and on a `space-store`; `store-test` (restart, threads, a crash at each
point of an op, import); `server-test` (the program, and one killed with SIGKILL
while a client works).
