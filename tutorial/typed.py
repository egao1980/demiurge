"""Types the commands of docs/TUTORIAL.md as they are written there, in a shell of this system
and a real terminal. Python's own library only. tutorial-test.lisp does the clicks.

    python3 typed.py install    the lines that install, for this system
    python3 typed.py run        the copy, the start of the space, and the visitor

`git clone` is not typed: this file is in the checkout that is tried."""

import os
import re
import shutil
import signal
import subprocess
import sys
import threading
import time

HERE = os.path.dirname(os.path.abspath(__file__))
WINDOWS = os.name == "nt"
SHELL = ["pwsh", "-NoProfile", "-Command"] if WINDOWS else ["bash", "-euc"]
SPACE = os.path.join(HERE, "my-house")
LET_IN = os.path.join(SPACE, "visitor.json")


def step(number):
    with open(os.path.join(HERE, "..", "docs", "TUTORIAL.md"), encoding="utf-8") as file:
        text = file.read()
    return re.search(rf"^## {number}\. .*?(?=^## )", text, re.M | re.S).group(0)


def blocks(kind, text):
    return re.findall(rf"^```{re.escape(kind)}\n(.*?)\n```$", text, re.M | re.S)


def typed(command, **options):
    print("$", command, flush=True)
    return subprocess.run(SHELL + [command], cwd=HERE, check=True, **options)


def install():
    lines = blocks("powershell" if WINDOWS else "sh", step(1))[0]
    if WINDOWS:
        # a line that fails ends it, as `bash -e` does
        lines = "$ErrorActionPreference = 'Stop'\n" + "\n".join(
            line + "\nif ($LASTEXITCODE) { exit $LASTEXITCODE }" for line in lines.splitlines())
    typed(lines)


class Console:
    """The command in a terminal of its own, 120 by 40."""

    def __init__(self, command):
        print("$", command, "(in a terminal)", flush=True)
        self.shown = b""
        if WINDOWS:
            hidden = subprocess.STARTUPINFO()
            hidden.dwFlags, hidden.wShowWindow = subprocess.STARTF_USESHOWWINDOW, subprocess.SW_HIDE
            self.process = subprocess.Popen(SHELL + [command], cwd=HERE, startupinfo=hidden,
                                            creationflags=subprocess.CREATE_NEW_CONSOLE)
            return
        import fcntl
        import pty
        import struct
        import termios
        ours, theirs = pty.openpty()
        fcntl.ioctl(theirs, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
        self.ours = ours
        self.process = subprocess.Popen(
            SHELL + [command], cwd=HERE, stdin=theirs, stdout=theirs, stderr=theirs,
            start_new_session=True, env={**os.environ, "TERM": "xterm-256color"},
            preexec_fn=lambda: fcntl.ioctl(0, termios.TIOCSCTTY, 0))
        os.close(theirs)
        threading.Thread(target=self.read, daemon=True).start()

    def read(self):
        try:
            while data := os.read(self.ours, 65536):
                self.shown += data
        except OSError:
            pass

    def wait_for(self, what, done, seconds):
        end = time.time() + seconds
        while not done():
            if self.process.poll() is not None or time.time() > end:
                sys.exit(f"{what}: not seen. {self.shown[-3000:].decode('utf-8', 'replace')}")
            time.sleep(0.5)
        print(what, flush=True)

    def end(self):
        """Ctrl+C, as the tutorial says; on Windows nobody can press it here."""
        if WINDOWS:
            # a process of the tree that is gone already makes taskkill fail
            subprocess.run(["taskkill", "/F", "/T", "/PID", str(self.process.pid)], check=False)
            self.process.wait(60)
            return
        os.write(self.ours, b"\x03")
        if self.process.wait(60):
            sys.exit(f"Ctrl+C: it ended with {self.process.returncode}")
        if os.path.exists(LET_IN):
            sys.exit("Ctrl+C: visitor.json is still there")
        print("Ctrl+C ended it", flush=True)


def run():
    shutil.rmtree(SPACE, ignore_errors=True)
    typed(blocks("copy", step(2))[0])
    with open(os.path.join(SPACE, "space.toml"), "a", encoding="utf-8") as file:
        file.write("\n" + blocks("toml add", step(2))[0] + "\n")
    console = Console(blocks("start", step(2))[0])
    try:
        console.wait_for("the space is open", lambda: os.path.exists(LET_IN), 1800)
        if not WINDOWS:
            console.wait_for("the console is on the screen",
                             lambda: b"You are owner" in console.shown, 60)
        visitor = blocks("start", step(8))[0]
        print("$", visitor, flush=True)
        # nobody clicks here, so the visitor is left waiting for the owner
        process = subprocess.Popen(SHELL + [visitor], cwd=HERE, stdin=subprocess.DEVNULL,
                                   stdout=subprocess.PIPE, text=True, encoding="utf-8",
                                   start_new_session=not WINDOWS)
        lines = []
        for line in process.stdout:
            lines.append(line)
            print("  ", line, end="", flush=True)
            if "Now I wait for the owner" in line:
                break
        if WINDOWS:
            subprocess.run(["taskkill", "/F", "/T", "/PID", str(process.pid)], check=False)
        else:
            os.killpg(process.pid, signal.SIGTERM)
        process.wait(60)
        if not lines or "Now I wait for the owner" not in lines[-1]:
            sys.exit("the visitor did not get to its question")
        if "I read repairs: 0 of them.\n" not in lines:
            sys.exit("the visitor read something else")
    finally:
        if console.process.poll() is None:
            console.end()
    shutil.rmtree(SPACE, ignore_errors=True)


{"install": install, "run": run}[sys.argv[1]]()
