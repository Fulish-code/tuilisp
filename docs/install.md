# Installing TUILISP

**Status.** TUILISP is not in the Quicklisp distribution and not on ocicl yet: publishing them is
part of the 1.0 release. Today you install it from a clone of the repository, as a local project.
This page will change when the release is published.

Contents: [requirements](#requirements) · [with Quicklisp](#with-quicklisp-local-project) ·
[with ASDF only](#with-asdf-only) · [the systems](#the-systems) · [implementations](#implementations) ·
[running the tests](#running-the-tests) · [running the examples](#running-the-examples)

## Requirements

- A Common Lisp implementation. SBCL 2.x is the development platform and the only one the tests have
  been run on locally. See [implementations](#implementations).
- [ASDF](https://asdf.common-lisp.dev) 3 (it comes with SBCL, CCL and ECL).
- [Quicklisp](https://www.quicklisp.org) for the dependencies of the optional systems and the tests. The
  core system `tuilisp` needs nothing else: you can load it with ASDF alone.
- For the real-terminal backend: a Unix terminal or the Windows console (including Windows
  Terminal). The test backend needs no terminal.

## With Quicklisp (local project)

Put the project in Quicklisp's `local-projects` directory, from where `ql:quickload` finds it and
loads its dependencies:

```sh
cd ~/quicklisp/local-projects
git clone https://github.com/Fulish-code/tuilisp
```

On Windows `~` is your user directory (`C:/Users/you/`); you can copy the folder instead of cloning.
Then, in a REPL (start a new Lisp image after adding the directory, or evaluate
`(ql:register-local-projects)`):

```lisp
(ql:quickload "tuilisp")          ; the core
(ql:quickload "tuilisp-app")      ; the application loop; loads tuilisp-ansi too
(tuilisp:version)                 ; => "0.10.0"
```

If the repository is elsewhere, do not copy it: add its directory to Quicklisp's local projects (a
symbolic link in `local-projects` works on Unix) or use the next section.

## With ASDF only

Tell ASDF where the `.asd` files are, by pushing the project directory (with a trailing slash) onto
the central registry, and load the system:

```lisp
(require :asdf)
(push #p"/path/to/tuilisp/" asdf:*central-registry*)
(asdf:load-system "tuilisp")
```

The same directory also holds `tuilisp-ansi.asd`, `tuilisp-app.asd` and `tuilisp-mezzano.asd`. Loading
`tuilisp` alone needs nothing but ASDF. The other systems need their dependencies to be loadable
(`cffi`, `babel`, `trivial-gray-streams` and `bordeaux-threads`): with Quicklisp installed, use
`ql:quickload` instead, which downloads them. You can also put the project in
`~/common-lisp/` (or `~/.local/share/common-lisp/source/`), where ASDF 3 looks without any
configuration.

## The systems

| System | What it is | Needs |
|---|---|---|
| `tuilisp` | The core: geometry, the layout solver, styles, text, buffers, the terminal and frame, backends (test backend and the ANSI escape-sequence encoder), events and the input parser, the widgets, and the macros and protocol of applications (`define-app`, `define-widget`, `with-layout`, `key-case`) | nothing but ASDF; portable ANSI Common Lisp, no threads |
| `tuilisp-ansi` | The real-terminal backend: raw mode, alternate screen, hidden cursor, window size and the keyboard and mouse input, on Unix (termios through libc) and Windows (kernel32) | `tuilisp`, `cffi`, `babel`, `trivial-gray-streams`, `uiop` |
| `tuilisp-app` | Runs an application in a thread of its own: the loop, a message queue, hot reloading, error recovery and inspection from the REPL | `tuilisp`, `tuilisp-ansi`, `bordeaux-threads`, and an implementation with threads |
| `tuilisp-mezzano` | A native backend for the [Mezzano](https://github.com/froggey/Mezzano) operating system: a compositor window with fonts, and its keys, mouse and resizes as events. `tuilisp-mezzano/pure`, the palette and key tables, loads anywhere | `tuilisp`; the rest runs inside Mezzano only (see `tools/mezzano/`) |
| `tuilisp/tests`, `tuilisp-app/tests`, `tuilisp-ansi/tests`, `tuilisp-mezzano/tests` | The test suites ([below](#running-the-tests)) | `fiveam` |

To print a screen or test a program you need only `tuilisp` (the test backend is in the core); to
run a program on a terminal use `tuilisp-ansi` (or `tuilisp-app` for the application loop with the
REPL free).

## Implementations

| Implementation | Status |
|---|---|
| SBCL 2.x on Linux and Windows | Developed and tested. All the suites pass. An interactive session was run on Linux (WSL, in a pseudo-terminal); the Windows console was driven by the tests but an interactive session in Windows Terminal was not run |
| CCL, ECL | The core is written to be portable and `.github/workflows/ci.yml` runs the core tests on both, but the suites have not been run on them locally. `tuilisp-ansi` and `tuilisp-app` have not been tried |
| Mezzano | The core, its test suite as it was in phase 5, and the `tuilisp-mezzano` backend were run in QEMU (see `tools/mezzano/`); a run of the complete suite for the release is pending |
| macOS and other Unix systems | Not tried |

Whatever your implementation, `tuilisp-app` needs threads (and a Bordeaux-Threads that supports
them), and `tuilisp-ansi` needs CFFI and a libc or the Windows console.

## Running the tests

From the project directory. The scripts load Quicklisp from `~/quicklisp/setup.lisp`, so
FiveAM and the other dependencies come from there; they exit with status 0 when everything passes:

```sh
sbcl --non-interactive --load scripts/run-tests.lisp < /dev/null          # the core
sbcl --non-interactive --load scripts/run-app-tests.lisp < /dev/null      # tuilisp-app (threads, no terminal)
```

(On Windows PowerShell, leave out `< /dev/null`; the tests do not read the terminal.) The same through
ASDF:

```lisp
(asdf:test-system "tuilisp")
(asdf:test-system "tuilisp-app")
(asdf:test-system "tuilisp-ansi")         ; the parts that need no terminal
(asdf:test-system "tuilisp-mezzano/tests") ; the parts that need no Mezzano
```

The core suite also checks that every exported symbol of `tuilisp` has a docstring. Two scripts help
with documentation: `scripts/check-docs.lisp` lists the exported symbols that have none, and
`scripts/gen-reference.lisp` regenerates [reference.md](reference.md).

For CCL or ECL use their batch options, which the scripts support:

```sh
ccl --batch --load scripts/run-tests.lisp
ecl --load scripts/run-tests.lisp
```

## Running the examples

The examples in `examples/` run on a real terminal with `tuilisp-ansi` (or `tuilisp-app`). Each file
starts with a comment that has the command; the shape is:

```sh
sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
     --eval '(ql:quickload "tuilisp-ansi")' --load examples/hello.lisp --eval '(quit)'
```

The quoting of `#p"..."` differs between shells (PowerShell and `cmd.exe` mangle the double quotes),
so on Windows put the same forms in a file and pass it to `--load`, as the
[tutorial](tutorial.md#6-running-it-on-windows-and-linux) does.

| Example | Needs | What it shows |
|---|---|---|
| `hello.lisp` | `tuilisp-ansi` | styled text and a box, redrawn on resize |
| `counter.lisp`, `counter-app.lisp` | `tuilisp-ansi` | input events: keys, mouse, resize |
| `counter-idiomatic.lisp` | `tuilisp-app` | the same counter with `define-app` |
| `todo.lisp` | `tuilisp-app` | the to-do list of the [tutorial](tutorial.md) |
| `data-widgets.lisp`, `data-widgets-idiomatic.lisp` | `tuilisp-ansi`, `tuilisp-app` | list, table, gauges, sparkline, bar chart |
| `graphics.lisp` | `tuilisp-ansi` | chart, canvas with the world map, calendar |
| `new-year.lisp` | `tuilisp-app`, `tuilisp-repl` | fireworks on a canvas, reprogrammed at a REPL while they fly |
| `dashboard.lisp` | `tuilisp-app` | tabs, gauges, sparkline, chart, bar chart and table on one screen |
| `panels.lisp` | `tuilisp-ansi` | scrolling and wrapping paragraphs |
| `crash.lisp` | `tuilisp-ansi` | an error inside `with-ansi-terminal`: the console comes back |
| `counter-mezzano.lisp`, `showcase-mezzano.lisp` | `tuilisp-mezzano` | the counter and a showcase in a Mezzano window |

For the examples that use `define-app` the entry point is the `main` function of the example's package,
for example `(tuilisp-todo:main)`. The headless way, without a terminal, is in the
[tutorial](tutorial.md) and in [repl-development.md](repl-development.md).
