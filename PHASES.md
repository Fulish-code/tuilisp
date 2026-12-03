# TUILISP roadmap

Goal: a terminal user interface (TUI) library for Common Lisp built on the same model as
[Ratatui](https://ratatui.rs): **immediate mode**, a double buffer with diffing, constraint-based
layout and a catalogue of composable widgets. This is not a line-by-line translation. The design
and observable behaviour are kept (the same test cases must produce the same buffer), but the API is
idiomatic Lisp (CLOS, generic functions, macros, the REPL).

## Starting decisions

| Topic | Decision | Reason |
|---|---|---|
| Target implementation | SBCL 2.x first; CCL and ECL later | SBCL ships `sb-unicode` and `sb-posix` and is fast |
| Build system | ASDF: `tuilisp` and `tuilisp/tests`, more subsystems when needed | De facto standard |
| Dependencies | Quicklisp; kept minimal: `cffi` (console), `fiveam` (tests) | Easy to distribute |
| Tests | FiveAM plus our own buffer comparison helpers | Port Ratatui's tests almost verbatim |
| Reference version | **Ratatui v0.30.2** (`ratatui-core` 0.1.2, `ratatui-widgets` 0.3.2, June 2026) | A fixed target |
| License | MIT, including Ratatui's MIT notice | Compatibility and attribution |
| Platforms | Windows (VT console) and Linux/macOS (termios) | Development happens on Windows |
| Packages | One public package, `tuilisp`, split into one source file per module | Simple to start with; can split later |

## Module map

| Ratatui (Rust) | TUILISP source module |
|---|---|
| `layout::{Rect, Position, Size, Margin, Offset, Alignment, Direction}` | `geometry` |
| `style::{Color, Modifier, Style, Stylize}`, `style::palette` | `style` |
| `text::{Span, Line, Text, Masked}` + `unicode-width` / `unicode-segmentation` | `unicode`, `text` |
| `buffer::{Buffer, Cell}`, `buffer::diff` | `buffer` |
| `backend::{Backend, TestBackend}`, `ratatui-crossterm` | `backend`, `backend-test`, `backend-ansi` |
| `terminal::{Terminal, Frame, Viewport}` | `terminal` |
| `layout::{Layout, Constraint, Flex}` + `kasuari` (Cassowary) | `layout`, `cassowary` |
| `widgets::{Widget, StatefulWidget}`, `WidgetRef` | generic functions `render` / `render-stateful` |
| `ratatui-widgets` (Block, Paragraph, List, Table…) | `widgets/*` |
| `symbols::*`, including `symbols::merge` | `symbols` |
| *crossterm* events (keyboard, mouse) | `input` (Ratatui delegates this; we need our own) |

See [docs/ratatui-notes.md](docs/ratatui-notes.md) for the source files and test counts behind each phase.

---

## Phase 0 — Groundwork (v0.0.x)

- Git repository, `.gitignore`, license, README with the closing note about Claude.
- Quicklisp; check that `cffi` and `fiveam` load on SBCL/Windows.
- ASDF skeleton: `tuilisp.asd`, `tuilisp/tests`, `src/`, `tests/`.
- Command-line test runner (`scripts/run-tests.lisp`).
- GitHub Actions CI: SBCL on Linux and Windows.
- Study Ratatui and record in `docs/ratatui-notes.md` which modules and tests each phase ports.

**Done when:** `(asdf:test-system "tuilisp")` passes locally and in CI with a trivial test.

**Status:** done.

## Phase 1 — Primitives: geometry and style (v0.1.0)

- `position`, `size`, `margin`, `offset`, `rect` (immutable structures), `alignment`, `direction`.
- `rect` operations: `area`, `inner`, `outer`, `intersection`, `union`, `intersects-p`,
  `contains-p`, `clamp`, `offset`, row/column/position iterators, saturating arithmetic at the edges.
- `color`: `:reset`, the 16 named colours, indexed (0–255), RGB; parsing from strings (`"#ff8800"`).
- `modifier` as a bit set (bold, dim, italic, underlined, slow/rapid blink, reversed, hidden, crossed out).
- `style`: fg, bg, underline colour, added/removed modifiers; `patch-style` with the same semantics
  as `Style::patch`.
- A `Stylize` equivalent: short functions (`(bold x)`, `(fg :red x)`) that work on styles, spans and lines.
- Tailwind and Material palettes (data only).

**Done when:** Ratatui's `Rect`, `Style` and `Color` tests are ported and pass.

**Status:** done. Tests that need spans or the layout system move to phases 2 and 6.

## Phase 2 — Unicode and text (v0.2.0)

- Column width per grapheme: a table generated from the Unicode data files (generator script in the
  repo), matching `unicode-width` ≥ 0.2 as Ratatui uses it.
- Grapheme segmentation (`sb-unicode:graphemes` on SBCL, a portable layer for other implementations).
- `span`, `line` (with alignment), `text` (with alignment and its own style), masked text.
- Automatic conversion from strings and lists; `width`, `height`, iteration over styled graphemes.
- Truncation and padding that respect wide characters (as `unicode-truncate` does).
- `style-of` / `restyle` methods for strings, characters and numbers (they become spans), with the
  remaining `Stylize` tests from phase 1.

**Done when:** widths are right for ASCII, CJK, emoji and combining marks; the `text` tests are ported.

## Phase 3 — Buffer (v0.3.0)

- `cell`: symbol (a one-grapheme string), fg, bg, underline colour, modifiers, `skip`.
- `buffer`: area plus a flat vector of cells; `index-of`, `pos-of`, `cell-at`.
- Writing: `set-string`, `set-stringn`, `set-span`, `set-line`, `set-style`, `merge`, `reset`.
- Wide characters: continuation cells and clean-up when overwritten.
- `buffer-diff`: the minimal list of changes between two buffers (the basis of efficient rendering).
- Test helpers: `buffer-from-lines`, `assert-buffer=` with a readable diff on failure.

**Done when:** the `Buffer`, `Cell` and diff tests (including wide characters) are ported and pass.

## Phase 4 — Terminal and backends (v0.4.0) — first real "hello world"

- Backend protocol as generic functions: `backend-draw`, `hide-cursor`, `show-cursor`,
  `cursor-position`, `set-cursor-position`, `clear`, `clear-region`, `backend-size`, `window-size`, `flush`.
- `test-backend`: an in-memory buffer for tests.
- `ansi-backend`: VT sequences (cursor movement, SGR with 16/256/RGB colours, modifiers), avoiding
  repeated sequences.
- Raw mode and the alternate screen: termios (`sb-posix`/CFFI) on Unix; `SetConsoleMode` with
  `ENABLE_VIRTUAL_TERMINAL_PROCESSING` on Windows.
- `terminal`: double buffer, `draw` with a `frame`, diff and flush, cursor, automatic resize.
- `frame`: `render-widget`, `render-stateful-widget`, `set-cursor-position`, `area`, frame counter.
- Viewports: fullscreen, inline and fixed; `insert-before`.
- A `with-terminal` macro that always restores the console (`unwind-protect`), including on errors
  and when leaving the debugger.

**Done when:** an example draws styled text in Windows Terminal and on Linux and leaves the console
intact when it exits, even after an error.

## Phase 5 — Input events (v0.5.0)

Ratatui leaves this to crossterm; we need our own layer.

- Non-blocking reads with a timeout (`poll-event`, `read-event`).
- Unix: escape sequence parser (keys, modifiers, optional kitty protocol), SGR mouse, bracketed paste,
  focus; resize through `SIGWINCH`.
- Windows: `ReadConsoleInputW` (keys, mouse, resize).
- One event representation for both: `key-event` (code, modifiers, kind), `mouse-event`, `resize-event`.
- A minimal application loop example (a counter driven by keys).

**Done when:** the interactive example responds to the keyboard, the mouse and resizing on both platforms.

## Phase 6 — Layout (v0.6.0) — the riskiest part

- `constraint`: `min`, `max`, `length`, `percentage`, `ratio`, `fill`.
- `layout`: direction, margins, `spacing` (including negative/overlapping), `flex` (`:start`, `:end`,
  `:center`, `:space-between`, `:space-around`, `:space-evenly`, `:legacy`).
- Our own Cassowary solver (a port of `kasuari`): variables, constraints with strengths, incremental
  dual simplex. Tested on its own before it is wired in.
- Rounding to cells exactly as Ratatui does; `split` and `split-with-spacers`.
- LRU cache of layout results.
- Helpers: `rect-centered`, `layout-areas` (to use with `destructuring-bind`).

**Done when:** Ratatui's full layout test suite (about 780 parameterised cases) yields the same rectangles.

## Phase 7 — Widget protocol and base widgets (v0.7.0)

- Generic functions `render (widget area buffer)` and `render-stateful (widget area buffer state)`;
  strings, `span`, `line` and `text` are widgets themselves.
- `symbols`: borders (plain, rounded, double, thick, quadrant…), bars, blocks, braille, markers,
  and border merging (`symbols::merge`, for collapsed borders).
- `block`: per-side borders, border types, titles (top/bottom, several alignments), padding, style,
  shadow.
- `paragraph`: line wrapping (word wrap and truncation, as `WordWrapper`/`LineTruncator`),
  scrolling, alignment, optional block, `line-count`/`line-width`.
- `clear` and `fill`.

**Done when:** the `Block` and `Paragraph` tests are ported; a demo with panels and scrolling long text.

## Phase 8 — Data widgets (v0.8.0)

- `list` + `list-state` (selection, scrolling, highlight symbol, direction).
- `table` + `table-state` (rows, cells, header/footer, widths from constraints, row, column and cell
  selection).
- `tabs`, `scrollbar` + `scrollbar-state`, `gauge`, `line-gauge`, `sparkline`, `bar-chart`
  (groups, horizontal and vertical bars).

**Done when:** each widget's tests are ported; a tabbed demo shows them all.

## Phase 9 — Graphics (v0.9.0)

- `canvas` with markers (braille, half block, block, dot, bar, pixel) and layers.
- Shapes: `line`, `rectangle`, `circle`, `points`, `map` (world map data in a separate file).
- `chart`: axes with labels and bounds, several `dataset`s (line, scatter, bar), positionable legend.
- Monthly `calendar` with per-date styles (dates computed in-house or with `local-time`).

**Done when:** the tests are ported; a live graphics demo (animated sine wave, world map).

## Phase 10 — Idiomatic API and REPL development (v0.10.0)

What Lisp brings that Rust does not:

- Declarative macros: `define-widget`, a layout DSL
  (`(with-layout (:vertical (:length 3) (:fill 1)) (header body) …)`), `with-styles`.
- Hot reloading: redefine a drawing function in the REPL and see the change without restarting the
  application (terminal in its own thread, works with SLIME/Sly).
- An optional application pattern (state + `update` + `view`, Elm style) on top of the core.
- Our own conditions and restarts (`terminal-too-small`, `restore-terminal`) instead of panics.

**Done when:** the demos rewritten with the idiomatic API are clearly shorter than their Rust versions.

## Phase 11 — Polish and 1.0 (v1.0.0)

- Performance: profile with `sb-sprof`, cut allocation in `buffer-diff` and the ANSI flush, type
  declarations on the hot path. Target: 60 fps on a 200×60 terminal.
- Portability: test on CCL and ECL; isolate what is SBCL-specific.
- Documentation: reference manual, tutorial (the counter, a to-do list), a "from Ratatui to TUILISP" guide.
- Gallery of examples ported from Ratatui (demo, demo2, gauge, table, chart, canvas, inline, popup…).
- Publish on Quicklisp and ocicl.

**Done when:** version 1.0.0 is tagged and published.

---

## Main risks

1. **Layout solver (phase 6).** Matching Ratatui's rounding exactly needs a faithful Cassowary.
   Mitigation: port the tests first and work against them.
2. **Windows console (phases 4 and 5).** Raw mode, events and resizing behave differently from Unix.
   Mitigation: test on Windows from day one and run CI on both platforms.
3. **Character width.** Emoji and ZWJ sequences vary between terminals. Mitigation: follow
   `unicode-width`'s rules exactly so we match Ratatui.
4. **Diff and flush performance** with a lot of consing. Mitigation: measure from phase 4 on.

## Dependency order

```
0 → 1 → 2 → 3 → 4 → 5
              ↘ 6 → 7 → 8 → 9 → 10 → 11
```

Phases 4–5 (terminal and input) and phase 6 (layout) depend only on the buffer, so they can move
forward in parallel.
