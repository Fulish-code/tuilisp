"""Check an application of tuilisp-app on a real pseudo-terminal (Linux or macOS).

  python3 tools/pty/drive-app.py

Starts SBCL on app-probe.lisp inside a pty, types keys, redefines the view of the running
application by dropping a file that the probe loads (as a REPL would), resizes the window and quits.
At each step it reads the screen of the application and the bytes written to the terminal. Needs
SBCL and Quicklisp in ~/quicklisp.
"""
import fcntl
import os
import pty
import select
import struct
import sys
import tempfile
import termios
import time

HERE = os.path.dirname(os.path.abspath(__file__))
WORK = tempfile.mkdtemp()
SCREEN = os.path.join(WORK, "screen.txt")
LOG = os.path.join(WORK, "log.txt")
COMMANDS = os.path.join(WORK, "commands.lisp")
os.environ.update(PROBE_SCREEN=SCREEN, PROBE_LOG=LOG, PROBE_COMMANDS=COMMANDS)

OUTPUT = bytearray()
FAILED = []


def winsize(fd, rows, cols):
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))


def drain(fd, seconds):
    end = time.time() + seconds
    while time.time() < end:
        if select.select([fd], [], [], 0.05)[0]:
            try:
                OUTPUT.extend(os.read(fd, 65536))
            except OSError:
                return


def screen():
    try:
        return open(SCREEN).read()
    except OSError:
        return ""


def wait_for(fd, text, seconds=10):
    end = time.time() + seconds
    while time.time() < end:
        drain(fd, 0.1)
        if text in screen():
            return True
    return False


def check(name, ok):
    print(("ok   " if ok else "FAIL ") + name)
    if not ok:
        FAILED.append(name)
        print("     screen was: " + repr(screen()))


pid, fd = pty.fork()
if pid == 0:
    os.execvp("sbcl", ["sbcl", "--noinform", "--non-interactive",
                       "--load", os.path.join(HERE, "app-probe.lisp")])
winsize(fd, 24, 80)
for _ in range(240):
    if os.path.exists(LOG) and "ready" in open(LOG).read():
        break
    drain(fd, 0.5)
check("the application starts", wait_for(fd, "probe v1 count 0 size 80x24"))
check("the terminal is in the alternate screen with a hidden cursor",
      b"\x1b[?1049h" in OUTPUT and b"\x1b[?25l" in OUTPUT)
os.write(fd, b"++")
check("keys reach the update function", wait_for(fd, "probe v1 count 2"))
with open(COMMANDS, "w") as commands:
    commands.write('(handler-bind ((warning (function muffle-warning)))\n'
                   '  (eval (quote (tuilisp:define-app probe ((count 0))\n'
                   '    (:update (state message) (tuilisp:key-case message (#\\+ (incf count 10)) (#\\q :quit)))\n'
                   '    (:view (state frame) (tuilisp:render-widget frame (format nil "probe v2 count ~D" count)\n'
                   '                                           (tuilisp:frame-area frame)))))))\n')
check("a redefined view shows with the state kept", wait_for(fd, "probe v2 count 2"))
os.write(fd, b"+")
check("a redefined update method changes behaviour", wait_for(fd, "probe v2 count 12"))
winsize(fd, 30, 100)
end = time.time() + 10
while time.time() < end and screen().count("\n") < 30:
    drain(fd, 0.1)
check("a resized window is noticed (the screen has 30 rows)", screen().count("\n") == 30)
os.write(fd, b"q")
for _ in range(100):
    drain(fd, 0.1)
    if os.path.exists(LOG) and "exited" in open(LOG).read():
        break
check("q quits the application", "exited STOPPED" in open(LOG).read())
check("the terminal is restored: main screen back and cursor shown",
      b"\x1b[?1049l" in OUTPUT and b"\x1b[?25h" in OUTPUT)
try:
    os.waitpid(pid, 0)
except OSError:
    pass
sys.exit(1 if FAILED else 0)
