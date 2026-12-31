# TUILISP

**Terminal user interfaces for Common Lisp, modelled on [Ratatui](https://ratatui.rs): write the
view, redefine it from the REPL while the program runs.**

[![CI](https://github.com/Fulish-code/tuilisp/actions/workflows/ci.yml/badge.svg)](https://github.com/Fulish-code/tuilisp/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

<p align="center">
  <img src="docs/images/dashboard.svg" width="824"
       alt="A dashboard with tabs, three gauges, a sparkline, a line chart, a bar chart and a table of services">
</p>

<!-- new-year-2027 -->
## Happy New Year 2027

<img src="docs/images/new-year-2027.gif" width="920"
     alt="Fireworks and Happy New Year 2027 in a terminal, reprogrammed at a REPL while they fly: the bursts become hearts, the sparks change color, and an error is shown in a box while the show goes on">

One program, never restarted. A function is redefined while it is in use, a method is added to
objects that are already flying, a macro adds the syntax that was missing, and a mistake is shown in
a box while the show goes on.

```lisp
(ql:quickload '("tuilisp-app" "tuilisp-repl"))
(load "examples/new-year.lisp")
(new-year:main)
```

The animation is drawn from the screens of [`examples/new-year.lisp`](examples/new-year.lisp) on the
test backend, by [`scripts/new-year-frames.lisp`](scripts/new-year-frames.lisp) and
`scripts/make-gif.py`.
<!-- /new-year-2027 -->

## Why TUILISP

- **No dependencies in the core.** Portable ANSI Common Lisp; the terminal, threads and foreign calls
  live in separate systems.
- **Behaves like Ratatui.** Immediate-mode rendering with a double buffer and diffing, a
  constraint-based layout solver and composable widgets. Its test cases are ported, and the API is
  idiomatic Lisp: CLOS, macros and conditions.
- **Hot reloading from the REPL.** Run the application in its own thread and redefine its view,
  update or widgets while it runs.
- **Tested on several Lisps.** CI runs the core tests on SBCL (Linux and Windows), CCL and ECL.
- **Runs on [Mezzano](https://github.com/froggey/Mezzano)** too, with a native window backend (see
  [what was verified](docs/install.md#implementations)).

## Quick start

You need [SBCL](https://www.sbcl.org) and [Quicklisp](https://www.quicklisp.org). Clone TUILISP into
Quicklisp's local projects:

```sh
git clone https://github.com/Fulish-code/tuilisp ~/quicklisp/local-projects/tuilisp
```

Then start `sbcl` in a terminal and run the dashboard of the picture above (`q` quits):

```lisp
(ql:quickload "tuilisp-app")
(load "~/quicklisp/local-projects/tuilisp/examples/dashboard.lisp")
(tuilisp-dashboard:main)
```

To write your own, follow the [tutorial](docs/tutorial.md): from hello world to a to-do list.

## A REPL in the terminal

```lisp
(ql:quickload "tuilisp-repl")
(tuilisp-repl:repl)
```

Multiline editing with indentation, completion, history, output that appears as it is written and
Ctrl+C to stop an endless loop. It is also a widget you can put inside your own application: see
[the REPL](docs/repl.md).

### Change the interface while it runs

<img src="docs/images/live.gif" width="920"
     alt="A REPL on the left and a panel on the right: setting variables and redefining the function that draws the panel changes it at once, and an error is shown in the panel while the program keeps running">

This is why Lisp: the program you are typing into is the program you are changing. Set a variable or
redefine the function that draws the panel, and the next frame shows it, with no rebuild and no
restart; a mistake is shown in the panel and the prompt stays.

```lisp
(ql:quickload "tuilisp-repl")
(load "examples/live.lisp")
(tuilisp-live:main)
```

The animation is drawn from the screens of [`examples/live.lisp`](examples/live.lisp) on the test
backend, by `scripts/demo-frames.lisp` and `scripts/make-gif.py`.

## Forms, dialogs and a command palette

On top of the widgets ported from Ratatui there are ones for asking the user something: a text
input (with placeholder, password mask and history), a confirm dialog, a modal window, a command
palette with fuzzy matching, a spinner and a line of key hints. See
[docs/widgets.md](docs/widgets.md), or run `examples/sign-up.lisp` and `examples/launcher.lisp`.

## Screenshots

<table>
  <tr>
    <td width="50%"><a href="examples/gallery/chart.lisp"><img src="docs/images/chart.svg" alt="Line charts and a bar chart"></a></td>
    <td width="50%"><a href="examples/gallery/demo.lisp"><img src="docs/images/map.svg" alt="A table of servers beside a world map drawn in braille"></a></td>
  </tr>
  <tr>
    <td width="50%"><a href="examples/gallery/table.lisp"><img src="docs/images/table.svg" alt="A table with multi-line rows, a selected cell and a scrollbar"></a></td>
    <td width="50%"><a href="examples/gallery/calendar.lisp"><img src="docs/images/calendar.svg" alt="The twelve months of a year as calendars with highlighted days"></a></td>
  </tr>
</table>

These pictures are not mock-ups: `scripts/screenshots.lisp` draws the examples on the test backend
and writes each screen as SVG. More in the [example gallery](examples/gallery/README.md).

## Built with TUILISP: a SQLite explorer

<p align="center">
  <a href="apps/sqlite-explorer/README.md"><img src="docs/images/sqlite-explorer.svg" width="744"
       alt="A terminal SQLite explorer: a list of tables, a table of query results and a line of SQL"></a>
</p>

[`apps/sqlite-explorer`](apps/sqlite-explorer/README.md) browses the tables and views of a database
and runs SQL on it, read-only unless asked otherwise. It drives the `sqlite3` program, with no
foreign code.

```sh
sbcl --script apps/sqlite-explorer/run.lisp bookshop.db
```

## Status

Version 0.10.0, before 1.0: the API may still change ([API policy](docs/api-policy.md)) and TUILISP is
not in Quicklisp or ocicl yet. Geometry, styles, Unicode text, the buffer and terminal, input events,
layout, the widgets (blocks, paragraphs, lists, tables, tabs, scrollbars, gauges, sparklines, bar
charts, charts, canvas, calendar) and the application API are done; [PHASES.md](PHASES.md) has the
roadmap and what is left.

The reference version is **Ratatui v0.30.2** (`ratatui-core` 0.1.2, `ratatui-widgets` 0.3.2). It is not
a line-by-line translation: observable behaviour follows Ratatui (the same test cases should produce
the same buffer).

## Documentation

| | |
|---|---|
| [Installation](docs/install.md) | Quicklisp and ASDF, the systems and what each needs, implementations, tests and examples |
| [Tutorial](docs/tutorial.md) | From hello world to a to-do list, step by step (`examples/todo.lisp`) |
| [Reference manual](docs/reference.md) | Every exported symbol with its lambda list and docstring, generated by `scripts/gen-reference.lisp` |
| [From Ratatui to TUILISP](docs/from-ratatui.md) | The mapping of types and functions, idiom differences, what is not ported |
| [The REPL](docs/repl.md) | `tuilisp-repl`: keys, options and putting it inside your application |
| [Developing from the REPL](docs/repl-development.md) | Running an application in a thread, hot reloading, errors, inspection |
| [API policy](docs/api-policy.md) | Public API, versioning, deprecation, naming conventions, the portability rule |
| [Performance](docs/performance.md) | Benchmarks of the rendering pipeline, where the time went, what was changed and what limits remain |
| [Ratatui study notes](docs/ratatui-notes.md) | The porting decisions, phase by phase |
| [Example gallery](examples/gallery/README.md) | Ten examples ported from Ratatui (popup, gauges, table, chart, canvas, flex, demo, calendar, inline, scrollbar), each runnable with one command |
| [Roadmap](PHASES.md) | The phases and what is done |

## Requirements

- [SBCL](https://www.sbcl.org) 2.x (CCL, ECL and Mezzano are targets; see [docs/install.md](docs/install.md))
- [Quicklisp](https://www.quicklisp.org), installed in `~/quicklisp`

## Running the tests

```sh
sbcl --non-interactive --load scripts/run-tests.lisp
```

Or from a REPL where ASDF can find the project:

```lisp
(asdf:test-system "tuilisp")
```

## Running on a terminal

The `tuilisp-ansi` system (needs `cffi`, `babel` and `trivial-gray-streams`, all in Quicklisp) puts a
real console behind the core: raw mode, alternate screen, hidden cursor and the OS window size, on
Unix (termios through libc) and Windows (kernel32). `with-ansi-terminal` restores it on exit, also
after an error.

```
sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
     --eval '(ql:quickload :tuilisp-ansi)' --load examples/hello.lisp --eval '(quit)'
```

`examples/crash.lisp` signals an error inside `with-ansi-terminal` to show the console coming back.
Tests that need no terminal: `(asdf:test-system "tuilisp-ansi")`.

## Idiomatic API and REPL development

What Lisp has and Rust does not. These are in the core, portable like the rest:

```lisp
(define-style *alert* :white :on :red :bold)               ; styles that compose, and can be redefined

(define-widget badge ((text "") (style *alert*))           ; a widget class and its RENDER method
  (:render (area buffer)                                   ; slots are variables here
    (buffer-set-string buffer (rect-x area) (rect-y area) text style)))

(define-app counter ((count 0))                            ; state, update, view
  (:update (state message)
    (key-case message (#\q :quit) ((:up #\+) (incf count))))
  (:view (state frame)
    (with-layout (:vertical 1 (:fill 1) :in frame) (head body)   ; areas from the layout solver
      (render-widget frame (make-badge :text "counter") head)
      (render-widget frame (format nil "Count: ~D" count) body))))
```

The system `tuilisp-app` (needs threads and `bordeaux-threads`) runs it in its own thread, so the REPL
stays free:

```lisp
(defparameter *app* (tuilisp-app:start-app 'counter))
(tuilisp-app:inspect-app *app*)                            ; state, errors and the screen as text
(tuilisp-app:app-send *app* (tuilisp:key-event #\+))       ; type a key
(defmethod tuilisp:app-view ((state counter) frame) ...)   ; redefine: the next frame uses it
```

A widget that fails is a red box, a failing view is a panel, a message that fails is dropped, a
terminal that is too small gets a message; all of these are conditions with restarts, and the loop keeps
going and restores the terminal when it ends. `examples/counter-idiomatic.lisp` and
`examples/data-widgets-idiomatic.lisp` are the counter and the data widgets tour written this way
(53 and 112 lines, against 86 and 144). The workflow, the errors, the thread-safety rules and what does
not hot-reload are in [docs/repl-development.md](docs/repl-development.md). Run the tests of
`tuilisp-app` with `sbcl --non-interactive --load scripts/run-app-tests.lisp < /dev/null`.

## Running on Mezzano

The `tuilisp-mezzano` system is a native backend for [Mezzano](https://github.com/froggey/Mezzano):
it draws the cells into a compositor window with the DejaVu Sans Mono fonts (bold, italic, wide
characters, any color, a block cursor) and turns the window's keys, mouse and resizes into TUILISP
events. There are no escape sequences; closing the window makes the event source signal
`event-source-closed`.

Build an image from a Mezzano checkout with its `MBuild` scripts, boot it, and load the core and the
backend from a file server or a disk (Mezzano has no ASDF; load the files of `tuilisp.asd`,
`tuilisp-mezzano.asd` and `mezzano/` in order, as `tools/mezzano/load-backend.lisp` does). Then:

```lisp
(load "examples/counter-mezzano.lisp")
(mezzano.supervisor:make-thread #'tuilisp-counter::main :name "TUILISP counter")
```

In your own code, `with-mezzano-terminal` replaces `with-ansi-terminal`:

```lisp
(tuilisp-mezzano:with-mezzano-terminal (terminal :title "My app" :columns 80 :rows 24 :events events)
  (draw terminal #'render)
  (read-event events))
```

`examples/showcase-mezzano.lisp` shows the colors, modifiers and wide characters. The parts that
need no Mezzano are tested on the host with `(asdf:test-system "tuilisp-mezzano/tests")`; the rest runs
inside Mezzano with `tools/mezzano/run-mezzano-tests.lisp` (see `tools/mezzano/mz.py`).

## Project layout

| Path | Contents |
|---|---|
| `tuilisp.asd` | ASDF systems `tuilisp` and `tuilisp/tests` |
| `src/` | Library sources |
| `ansi/`, `tuilisp-ansi.asd` | Real-terminal backend (Unix and Windows) |
| `mezzano/`, `tuilisp-mezzano.asd` | Native Mezzano backend |
| `app/`, `tuilisp-app.asd` | Application loop in a thread, message queue, hot reloading, inspection |
| `repl/` | The integrated REPL: `tuilisp-repl/core` (portable) and `tuilisp-repl` |
| `apps/` | Complete applications built on the library: the [SQLite explorer](apps/sqlite-explorer/README.md) |
| `examples/` | Runnable examples; `examples/gallery/` has the ports of the Ratatui examples |
| `tools/mezzano/` | Scripts to run and test TUILISP in Mezzano under QEMU |
| `tools/pty/` | Checks on a Linux pseudo-terminal: the input parser and a running application |
| `tests/` | FiveAM test suite |
| `scripts/` | Command-line helpers: test runners, `check-docs.lisp`, `gen-reference.lisp`, `screenshots.lisp` and the data generators |
| `docs/` | The [documentation](#documentation): tutorial, reference, guides, policy and design notes |
| `PHASES.md` | Roadmap |

## Contributing

Bug reports and pull requests are welcome; see [CONTRIBUTING.md](CONTRIBUTING.md).

## License

MIT. TUILISP ports parts of Ratatui's design, algorithms and tests; Ratatui's own MIT
notice is included in [LICENSE](LICENSE).

---

*Developed with the help of Claude (Anthropic).*
