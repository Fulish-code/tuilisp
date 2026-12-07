# TUILISP

Immediate-mode terminal user interfaces for Common Lisp, modelled on
[Ratatui](https://ratatui.rs).

> **Status:** early development. Phases 1 to 3 of the [roadmap](PHASES.md) (geometry, styles,
> Unicode widths, styled text and the cell buffer) are done; there is nothing to draw on a terminal yet.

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

## Project layout

| Path | Contents |
|---|---|
| `tuilisp.asd` | ASDF systems `tuilisp` and `tuilisp/tests` |
| `src/` | Library sources |
| `tests/` | FiveAM test suite |
| `scripts/` | Command-line helpers |
| `docs/` | Design notes, including the [Ratatui study notes](docs/ratatui-notes.md) |
| `PHASES.md` | Roadmap |

## License

MIT. TUILISP ports parts of Ratatui's design, algorithms and tests; Ratatui's own MIT
notice is included in [LICENSE](LICENSE).

---

*Developed with the help of Claude (Anthropic).*
