# A space in your editor

An editor that speaks the [Agent Client Protocol](https://agentclientprotocol.com), such as Zed,
gets a demiurge space in its agent panel. What it does and refuses:
[docs/ACP-AGENT.md](../../docs/ACP-AGENT.md).

You need `cl-repo` ([how to install it](https://github.com/egao1980/cl-repository#install)) and an
editor. This directory is enough; the rest comes from the published packages.

## 1. Make the command

In this directory (on Windows `cl-repo.cmd` in place of `cl-repo`):

```
cl-repo bundle
```

It takes some minutes the first time. Then the command is there, with its libraries beside it:

| | |
|---|---|
| macOS, Linux | `dist/demiurge-acp/demiurge-acp` |
| Windows | `dist\demiurge-acp\demiurge-acp.exe` |

Keep the directory `dist/demiurge-acp` whole when you move it. Try it:

```
dist/demiurge-acp/demiurge-acp --help
```

## 2. Your space and your model

`space/` is a small space to start with, and its person is `local`: you. `model.toml` says which
model answers. Without one that answers, the commands still work: type `/` in the panel.

## 3. Zed

Command palette, "zed: open settings file". Add this, with the full paths of your machine:

```json
{
  "agent_servers": {
    "Demiurge": {
      "type": "custom",
      "command": "/full/path/to/dist/demiurge-acp/demiurge-acp",
      "args": ["--space", "/full/path/to/space", "--expert", "/full/path/to/model.toml"],
      "env": {}
    }
  }
}
```

On Windows a `\` is written twice, or as `/`:

```json
{
  "agent_servers": {
    "Demiurge": {
      "type": "custom",
      "command": "C:/demiurge/dist/demiurge-acp/demiurge-acp.exe",
      "args": ["--space", "C:/demiurge/space", "--expert", "C:/demiurge/model.toml"],
      "env": {}
    }
  }
}
```

Open the agent panel, and start a new thread with "Demiurge" in the menu of the `+`. Another
editor wants the same three things: the command, its arguments, standard input and output.

**Zed can be set to allow what an agent asks.** Leave that off for this agent: it would say yes
in your place.

## When it does not start

What is wrong is on the standard error of the command; in Zed: "dev: open acp logs".

| It says | |
|---|---|
| `missing required option --space` | the arguments are not in the settings |
| `... is no person in the space ...` | name one with `--member`, or declare the member `local` |
| `The space ... is open in another window` | one window at a time has a space |
