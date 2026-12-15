# TUILISP

Immediate-mode terminal user interfaces for Common Lisp, modelled on
[Ratatui](https://ratatui.rs).

> **Status:** early development. Phases 1 to 10 of the [roadmap](PHASES.md) (geometry, styles,
> Unicode widths, styled text, the cell buffer, backends, the terminal, input events, the layout
> solver, the widgets up to the graphics widgets, and the idiomatic API with REPL development) are
> done. You can draw styled cells on a terminal,
> read keys, mouse and resize events, split areas with constraints, and render text, blocks
> (borders, titles, padding, shadows), paragraphs (wrapping, scrolling, alignment), `clear` and
> `fill`, lists, tables, tabs, scrollbars, gauges, sparklines and bar charts
> (`examples/data-widgets.lisp`), and draw on a canvas (shapes, a world map), plot charts and show a
> monthly calendar (`examples/graphics.lisp`). You can write an application as a state with `update`
> and `view` methods, run it in its own thread and redefine its view from the REPL while it runs
> (`examples/counter-idiomatic.lisp`, [docs/repl-development.md](docs/repl-development.md)).

TUILISP rebuilds Ratatui's design in Common Lisp: an immediate-mode renderer with a
double buffer and diffing, a constraint-based layout system and a catalogue of composable
widgets. It is not a line-by-line translation. Observable behaviour follows Ratatui (the
same test cases should produce the same buffer), while the API is written as idiomatic
Lisp: CLOS, generic functions, macros and REPL-driven development.

The reference version is **Ratatui v0.30.2** (`ratatui-core` 0.1.2, `ratatui-widgets` 0.3.2).

## Requirements

- [SBCL](https://www.sbcl.org) 2.x (other implementations are planned for later)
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
| `examples/` | Runnable examples |
| `tools/mezzano/` | Scripts to run and test TUILISP in Mezzano under QEMU |
| `tools/pty/` | Checks on a Linux pseudo-terminal: the input parser and a running application |
| `tests/` | FiveAM test suite |
| `scripts/` | Command-line helpers |
| `docs/` | Design notes, including the [Ratatui study notes](docs/ratatui-notes.md) and the [REPL development guide](docs/repl-development.md) |
| `PHASES.md` | Roadmap |

## License

MIT. TUILISP ports parts of Ratatui's design, algorithms and tests; Ratatui's own MIT
notice is included in [LICENSE](LICENSE).

---

*Developed with the help of Claude (Anthropic).*
