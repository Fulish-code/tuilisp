# TUILISP

Immediate-mode terminal user interfaces for Common Lisp, modelled on
[Ratatui](https://ratatui.rs).

> **Status:** early development. Phases 1 to 4 of the [roadmap](PHASES.md) (geometry, styles,
> Unicode widths, styled text, the cell buffer, backends and the terminal) are done. You can draw
> styled cells on a terminal; there are no widgets, layout or input yet.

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

## Project layout

| Path | Contents |
|---|---|
| `tuilisp.asd` | ASDF systems `tuilisp` and `tuilisp/tests` |
| `src/` | Library sources |
| `ansi/`, `tuilisp-ansi.asd` | Real-terminal backend (Unix and Windows) |
| `examples/` | Runnable examples |
| `tests/` | FiveAM test suite |
| `scripts/` | Command-line helpers |
| `docs/` | Design notes, including the [Ratatui study notes](docs/ratatui-notes.md) |
| `PHASES.md` | Roadmap |

## License

MIT. TUILISP ports parts of Ratatui's design, algorithms and tests; Ratatui's own MIT
notice is included in [LICENSE](LICENSE).

---

*Developed with the help of Claude (Anthropic).*
