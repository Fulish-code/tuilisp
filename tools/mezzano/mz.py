"""Control the Mezzano test VM over QMP: screenshots, typing and evaluating Lisp.

  python -I tools/mezzano/mz.py shot PNG
  python -I tools/mezzano/mz.py type TEXT
  python -I tools/mezzano/mz.py mouse move X Y            # pixels on the 1024x768 screen
  python -I tools/mezzano/mz.py mouse click X Y [left|right|middle]
  python -I tools/mezzano/mz.py mouse drag X1 Y1 X2 Y2    # e.g. a window border, to resize it
  python -I tools/mezzano/mz.py mouse wheel up|down
  python -I tools/mezzano/mz.py eval FILE.lisp   # forms are evaluated inside Mezzano
  python -I tools/mezzano/mz.py tests            # the whole TUILISP suite, summary on stdout
  python -I tools/mezzano/mz.py mezzano-tests    # the Mezzano backend tests (they open windows)

Typing goes to the window that has the keyboard focus, so eval, tests and mezzano-tests click the
Lisp REPL first (see REPL_SPOT). Only one script may talk to QMP at a time.
"""
import json
import os
import shutil
import socket
import sys
import time

SHIFTED = {
    '!': '1', '#': '3', '$': '4', '%': '5', '^': '6', '&': '7', '*': '8',
    '(': '9', ')': '0', '_': 'minus', '+': 'equal', '{': 'bracket_left',
    '}': 'bracket_right', '|': 'less', ':': 'semicolon', '"': '2', '@': 'apostrophe',
    '<': 'comma', '>': 'dot', '?': 'slash', '~': 'backslash',
}
PLAIN = {
    ' ': 'spc', '\n': 'ret', '-': 'minus', '=': 'equal', '[': 'bracket_left',
    ']': 'bracket_right', ';': 'semicolon', "'": 'apostrophe',
    ',': 'comma', '.': 'dot', '/': 'slash', '`': 'grave_accent', '#': 'backslash',
    '\\': 'less',
}


def keys_for(ch):
    if ch in PLAIN:
        return [PLAIN[ch]]
    if ch in SHIFTED:
        return ['shift', SHIFTED[ch]]
    if ch.isupper():
        return ['shift', ch.lower()]
    return [ch]


class Qmp:
    def __init__(self, host="127.0.0.1", port=4444):
        self.sock = socket.create_connection((host, port), timeout=30)
        self.file = self.sock.makefile("rw")
        self.file.readline()
        self.call("qmp_capabilities")

    def call(self, cmd, **args):
        self.file.write(json.dumps({"execute": cmd, "arguments": args}) + "\n")
        self.file.flush()
        while True:
            reply = json.loads(self.file.readline())
            if "return" in reply or "error" in reply:
                return reply

    def shot(self, path):
        return self.call("screendump", filename=path, format="png")

    def type(self, text, delay=0.03):
        for ch in text:
            keys = [{"type": "qcode", "data": k} for k in keys_for(ch)]
            self.call("send-key", keys=keys, **{"hold-time": 20})
            time.sleep(delay)


def _mouse_methods(cls):
    """The pointer is relative (PS/2): go to a corner first, which the compositor clamps, then
    move by the wanted distance in steps the PS/2 packets can carry."""
    def rel(self, dx, dy, step=60):
        while dx or dy:
            sx = max(-step, min(step, dx))
            sy = max(-step, min(step, dy))
            self.call("input-send-event", events=[
                {"type": "rel", "data": {"axis": "x", "value": sx}},
                {"type": "rel", "data": {"axis": "y", "value": sy}}])
            dx -= sx
            dy -= sy
            time.sleep(0.02)

    def move(self, x, y):
        self.rel(-2000, -2000)
        self.rel(x, y)
        time.sleep(0.1)

    def button(self, name, down):
        self.call("input-send-event", events=[
            {"type": "btn", "data": {"button": name, "down": down}}])
        time.sleep(0.1)

    cls.rel, cls.move, cls.button = rel, move, button
    return cls


_mouse_methods(Qmp)

VM_DIR = "D:/mezzano-vm"
LOAD = '(load "REMOTE:/mnt/d/TUILISP/tools/mezzano/%s.lisp")\n'


def wait_for(path, marker, timeout):
    end = time.time() + timeout
    while time.time() < end:
        if os.path.exists(path):
            with open(path, encoding="utf-8", errors="replace") as f:
                text = f.read()
            if marker(text):
                return text
        time.sleep(2)
    raise SystemExit("timeout waiting for " + path)


# A spot of the Lisp REPL window that new windows (opened in the middle) do not cover; the REPL
# starts at (192, 144), move it down to make the spot valid. MZ_REPL_SPOT=X,Y overrides it.
REPL_SPOT = tuple(int(v) for v in os.environ.get("MZ_REPL_SPOT", "500,700").split(","))


def run_in_vm(q, script, result, marker, timeout):
    """Type the load of SCRIPT into the REPL and wait for the result file. A window that was
    opened since takes the keyboard focus, so click the REPL first."""
    if os.path.exists(result):
        os.remove(result)
    q.move(*REPL_SPOT)
    q.button("left", True)
    q.button("left", False)
    q.type(LOAD % script)
    return wait_for(result, marker, timeout)


if __name__ == "__main__":
    q = Qmp()
    if sys.argv[1] == "shot":
        print(q.shot(sys.argv[2]))
    elif sys.argv[1] == "eval":
        shutil.copyfile(sys.argv[2], VM_DIR + "/in.lisp")
        text = run_in_vm(q, "eval", VM_DIR + "/out.txt", lambda t: "<<done>>" in t, 900)
        print(text.replace("<<done>>\n", ""), end="")
    elif sys.argv[1] == "tests":
        text = run_in_vm(q, "run-tests", VM_DIR + "/result.txt",
                         lambda t: "Ran " in t or "ERROR" in t, 3600)
        print("\n".join(l[:300] for l in text.splitlines() if not l.startswith(";;")))
    elif sys.argv[1] == "mezzano-tests":
        text = run_in_vm(q, "run-mezzano-tests", VM_DIR + "/result.txt",
                         lambda t: "Ran " in t or "ERROR" in t, 600)
        print("\n".join(l[:300] for l in text.splitlines() if not l.startswith(";;")))
    elif sys.argv[1] == "mouse":
        action, args = sys.argv[2], sys.argv[3:]
        if action == "move":
            q.move(int(args[0]), int(args[1]))
        elif action == "click":
            q.move(int(args[0]), int(args[1]))
            name = args[2] if len(args) > 2 else "left"
            q.button(name, True)
            q.button(name, False)
        elif action == "drag":
            x1, y1, x2, y2 = map(int, args[:4])
            q.move(x1, y1)
            q.button("left", True)
            q.rel(x2 - x1, y2 - y1, step=20)
            time.sleep(0.2)
            q.button("left", False)
        elif action == "wheel":
            name = "wheel-" + args[0]
            q.button(name, True)
            q.button(name, False)
    elif sys.argv[1] == "type":
        q.type(sys.argv[2].replace("\\n", "\n"))
