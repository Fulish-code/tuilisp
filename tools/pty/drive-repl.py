"""Check the REPL on a real pseudo-terminal (Linux or macOS).

  python3 tools/pty/drive-repl.py

Starts SBCL on repl-probe.lisp inside a pty, types as a user would and reads the screen back with a
very small terminal emulator that knows only what TUILISP writes. Needs SBCL and Quicklisp in
~/quicklisp.
"""
import codecs
import fcntl
import os
import pty
import re
import select
import struct
import sys
import termios
import time

HERE = os.path.dirname(os.path.abspath(__file__))
SEQUENCE = re.compile(r"\x1b\[([0-?]*)([ -/]*)([@-~])")

OUTPUT = bytearray()
FAILED = []
ROWS, COLS = 24, 80


class Screen:
    def __init__(self):
        self.cells = [[" "] * COLS for _ in range(ROWS)]
        self.x = self.y = 0
        self.decoder = codecs.getincrementaldecoder("utf-8")("replace")
        self.pending = ""

    def feed(self, data):
        text = self.pending + self.decoder.decode(data)
        self.pending = ""
        i = 0
        while i < len(text):
            char = text[i]
            if char == "\x1b":
                match = SEQUENCE.match(text, i)
                if not match:
                    if len(text) - i < 16:
                        self.pending = text[i:]
                        return
                    i += 2
                    continue
                self.control(match.group(1), match.group(3))
                i = match.end()
                continue
            if char == "\r":
                self.x = 0
            elif char == "\n":
                self.y = min(ROWS - 1, self.y + 1)
            elif char >= " ":
                if self.x < COLS and self.y < ROWS:
                    self.cells[self.y][self.x] = char
                self.x += 1
            i += 1

    def control(self, parameters, final):
        if final == "H":
            parts = [int(p) if p else 1 for p in parameters.split(";")] if parameters else [1, 1]
            self.y, self.x = parts[0] - 1, (parts[1] if len(parts) > 1 else 1) - 1
        elif (final == "J" and parameters in ("2", "3")) or (final == "h" and parameters == "?1049"):
            self.cells = [[" "] * COLS for _ in range(ROWS)]

    def text(self):
        return "\n".join("".join(row).rstrip() for row in self.cells)


SCREEN = Screen()


def winsize(fd, rows, cols):
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))


def drain(fd, seconds):
    end = time.time() + seconds
    while time.time() < end:
        if select.select([fd], [], [], 0.05)[0]:
            try:
                data = os.read(fd, 65536)
            except OSError:
                return
            OUTPUT.extend(data)
            SCREEN.feed(data)


def wait_for(fd, pattern, seconds=10):
    end = time.time() + seconds
    while time.time() < end:
        drain(fd, 0.1)
        if re.search(pattern, SCREEN.text(), re.M):
            return True
    return False


def check(name, ok):
    print(("ok   " if ok else "FAIL ") + name)
    if not ok:
        FAILED.append(name)
        print("     screen was:\n" + SCREEN.text())


def send(fd, text):
    os.write(fd, text.encode("utf-8"))


pid, fd = pty.fork()
if pid == 0:
    os.execvp("sbcl", ["sbcl", "--noinform", "--non-interactive",
                       "--load", os.path.join(HERE, "repl-probe.lisp")])
winsize(fd, ROWS, COLS)
check("the REPL starts", wait_for(fd, r"^CL-USER>", 300))
send(fd, "(+ 40 2)\r")
check("a form is evaluated", wait_for(fd, r"^42$"))
send(fd, "(defun f (x)\r(* x x))\r(f 12)\r")
check("a form of several lines is evaluated", wait_for(fd, r"^144$"))
send(fd, '(format t "canci\u00f3n \u2500\u2500 ok~%")\r')
check("text that is not ASCII goes in and out", wait_for(fd, "^canci\u00f3n \u2500\u2500 ok$"))
send(fd, "(loop (sleep 0.01))\r")
check("a running evaluation is shown", wait_for(fd, "evaluating"))
send(fd, "\x03")
check("Ctrl+C interrupts it", wait_for(fd, r"; Interrupted"))
send(fd, "(break)\r")
check("break returns to the REPL", wait_for(fd, r"SIMPLE-CONDITION: break"))
send(fd, "(multiple-value-b\t")
check("Tab completes", wait_for(fd, r"\(multiple-value-bind"))
send(fd, "\x03")
send(fd, "\x1b[A")
check("Up brings back the last input", wait_for(fd, r"CL-USER> \(break\)\n(.*\n)*.*CL-USER> \(break\)"))
send(fd, "\x03:quit\r")
for _ in range(100):
    drain(fd, 0.1)
    if b"PROBE-EXITED" in OUTPUT:
        break
check(":quit leaves", b"PROBE-EXITED" in OUTPUT)
check("the terminal is restored: main screen back and cursor shown",
      b"\x1b[?1049l" in OUTPUT and b"\x1b[?25h" in OUTPUT)
try:
    os.waitpid(pid, 0)
except OSError:
    pass
sys.exit(1 if FAILED else 0)
