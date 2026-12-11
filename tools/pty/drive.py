"""Check the Unix input path on a real pseudo-terminal (Linux or macOS).

  python3 tools/pty/drive.py

Starts SBCL on probe.lisp inside a pty, types keys, mouse, paste and focus sequences, resizes
the window, and prints the events the program read. Needs SBCL and Quicklisp in ~/quicklisp.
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
LOG = os.path.join(tempfile.mkdtemp(), "events.txt")
os.environ["PROBE_LOG"] = LOG

CHUNKS = [b"a", b"\x1b[A", b"\x1b[1;5C", "é€".encode(), b"\x1b[<0;10;5M", b"\x1b[<0;10;5m",
          b"\x1b[200~hi\x1b[201~", b"\x1b[I", b"\x1b", b"x"]
EXPECTED = 13


def winsize(fd, rows, cols):
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))


def drain(fd, seconds):
    end = time.time() + seconds
    while time.time() < end:
        if select.select([fd], [], [], 0.05)[0]:
            try:
                os.read(fd, 65536)
            except OSError:
                return


pid, fd = pty.fork()
if pid == 0:
    os.execvp("sbcl", ["sbcl", "--noinform", "--non-interactive",
                       "--load", os.path.join(HERE, "probe.lisp")])
winsize(fd, 24, 80)
for _ in range(240):
    if os.path.exists(LOG) and "ready" in open(LOG).read():
        break
    time.sleep(0.5)
for chunk in CHUNKS:
    os.write(fd, chunk)
    drain(fd, 0.4)
winsize(fd, 30, 100)
drain(fd, 0.8)
os.write(fd, b"q")
drain(fd, 2)
events = open(LOG).read().splitlines()[1:]
print("\n".join(events))
sys.exit(0 if len(events) == EXPECTED else 1)
