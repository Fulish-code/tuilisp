# TUILISP roadmap

Goal: a terminal user interface (TUI) library for Common Lisp built on the same model as
[Ratatui](https://ratatui.rs): **immediate mode**, a double buffer with diffing, constraint-based
layout and a catalogue of composable widgets. This is not a line-by-line translation. The design
and observable behaviour are kept (the same test cases must produce the same buffer), but the API is
idiomatic Lisp (CLOS, generic functions, macros, the REPL).

TUILISP is meant to be a real library for real programs, not a curiosity: it must run on every
serious Common Lisp, including [Mezzano](https://github.com/froggey/Mezzano), a Lisp operating
system with no C FFI, no POSIX and no classic terminal. This shapes the architecture: a portable,
dependency-free core and separate, pluggable backends.

## Starting decisions

| Topic | Decision | Reason |
|---|---|---|
| Target implementations | SBCL, CCL, ECL and Mezzano; SBCL is the development platform | A library for every serious Common Lisp |
| Portability rule | The core (`tuilisp`) is portable ANSI Common Lisp: no `sb-*` or other implementation packages, no FFI, no reader conditionals for specific implementations | It must load unchanged on Mezzano |
| Dependencies | The core has **none**. Backends may have their own (e.g. `cffi` for the ANSI backend); `fiveam` is test-only | Easy to load anywhere, including Mezzano |
| Build system | ASDF: `tuilisp` (core), `tuilisp/tests`, and one system per backend (`tuilisp-ansi`, `tuilisp-mezzano`…) | Platform code stays out of the core |
| Unicode data | Generated from the exact crates Ratatui uses (`unicode-width` 0.2.2, `unicode-segmentation` 1.13.3), not from the implementation | Same widths and graphemes everywhere, matching Ratatui |
| Quality bar | Stable documented API, semantic versioning, deprecation before removal from 1.0 on | Programs must be able to depend on it |
| Tests | FiveAM plus our own buffer comparison helpers | Port Ratatui's tests almost verbatim |
| Reference version | **Ratatui v0.30.2** (`ratatui-core` 0.1.2, `ratatui-widgets` 0.3.2, June 2026) | A fixed target |
| License | MIT, including Ratatui's MIT notice | Compatibility and attribution |
| Platforms | Windows (VT console), Linux/macOS (termios), Mezzano (native window) | Development happens on Windows |
| Packages | One public package, `tuilisp`, split into one source file per module | Simple to start with; can split later |

## Module map

| Ratatui (Rust) | TUILISP source module |
|---|---|
| `layout::{Rect, Position, Size, Margin, Offset, Alignment, Direction}` | `geometry` |
| `style::{Color, Modifier, Style, Stylize}`, `style::palette` | `style` |
| `text::{Span, Line, Text, Masked}` + `unicode-width` / `unicode-segmentation` | `unicode`, `text` |
| `buffer::{Buffer, Cell}`, `buffer::diff` | `buffer` |
| `backend::{Backend, TestBackend}` | `backend`, `backend-test` (core) |
| `ratatui-crossterm` | system `tuilisp-ansi` (Windows, Linux, macOS) |
| — | system `tuilisp-mezzano` (native Mezzano backend) |
| `terminal::{Terminal, Frame, Viewport}` | `terminal` |
| `layout::{Layout, Constraint, Flex}` + `kasuari` (Cassowary) | `layout`, `cassowary` |
| `widgets::{Widget, StatefulWidget}`, `WidgetRef` | generic functions `render` / `render-stateful` |
| `ratatui-widgets` (Block, Paragraph, List, Table…) | `widgets/*` |
| `symbols::*`, including `symbols::merge` | `symbols` |
| *crossterm* events (keyboard, mouse) | event protocol in the core; readers in each backend system |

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
- Grapheme segmentation: our own UAX #29 implementation, with property tables generated from
  `unicode-segmentation` (no dependency on `sb-unicode`, so the core stays portable Common Lisp).
- `span`, `line` (with alignment), `text` (with alignment and its own style), masked text.
- Automatic conversion from strings and lists; `width`, `height`, iteration over styled graphemes.
- Truncation and padding that respect wide characters (as `unicode-truncate` does).
- `style-of` / `restyle` methods for strings, characters and numbers (they become spans), with the
  remaining `Stylize` tests from phase 1.

**Done when:** widths are right for ASCII, CJK, emoji and combining marks; the `text` tests are ported.

**Status:** done. The tests that render into a `Buffer` (the `widget` modules of `span.rs`, `line.rs`
and `text.rs`) move to phase 7 with the rendering code (`render_with_alignment`,
`spans_after_width`), since they go through the `Widget` trait; `buffer/cell_width.rs` (halfwidth
katakana marks) was ported in phase 3.

## Phase 3 — Buffer (v0.3.0)

- `cell`: symbol (a one-grapheme string), fg, bg, underline colour, modifiers, `skip`.
- `buffer`: area plus a flat vector of cells; `index-of`, `pos-of`, `cell-at`.
- Writing: `set-string`, `set-stringn`, `set-span`, `set-line`, `set-style`, `merge`, `reset`.
- Wide characters: continuation cells and clean-up when overwritten.
- `buffer-diff`: the minimal list of changes between two buffers (the basis of efficient rendering).
- Test helpers: `buffer-from-lines`, `assert-buffer=` with a readable diff on failure.

**Done when:** the `Buffer`, `Cell` and diff tests (including wide characters) are ported and pass.

**Status:** done. `Cell::merge_symbol` (box drawing merge) moves to phase 7 with `symbols::merge`, and
so do the span, line and text rendering tests that were left from phase 2.

## Phase 4 — Terminal and backends (v0.4.0) — first real "hello world"

In the core (portable, no dependencies):

- Backend protocol as generic functions: `backend-draw`, `hide-cursor`, `show-cursor`,
  `cursor-position`, `set-cursor-position`, `clear`, `clear-region`, `backend-size`, `window-size`, `flush`.
  It must not assume a byte stream or escape sequences: a backend may draw pixels (Mezzano).
- `test-backend`: an in-memory buffer for tests.
- An ANSI/VT sequence writer over any character stream (cursor movement, SGR with 16/256/RGB
  colours, modifiers, avoiding repeated sequences). Pure Lisp, so it also serves terminal
  emulators such as Mezzano's xterm widget and network connections (telnet/SSH servers).

In the separate system `tuilisp-ansi` (may depend on CFFI):

- Raw mode and the alternate screen: termios on Unix; `SetConsoleMode` with
  `ENABLE_VIRTUAL_TERMINAL_PROCESSING` on Windows. Implementation-specific code lives only here.

In the core again:

- `terminal`: double buffer, `draw` with a `frame`, diff and flush, cursor, automatic resize.
- `frame`: `render-widget`, `render-stateful-widget`, `set-cursor-position`, `area`, frame counter.
- Viewports: fullscreen, inline and fixed; `insert-before`.
- A `with-terminal` macro that always restores the console (`unwind-protect`), including on errors
  and when leaving the debugger.

**Done when:** an example draws styled text in Windows Terminal and on Linux and leaves the console
intact when it exits, even after an error.

**Status:** done. The core (backend protocol, test and ANSI backends, terminal, frame, viewports) is portable;
`tuilisp-ansi` holds raw mode for Unix and Windows. Checked on Windows (SBCL) and Linux under WSL; macOS, CCL and ECL
are untested there. Cursor queries for inline viewports wait for the input layer in phase 5.

## Phase 5 — Input events and the Mezzano backend (v0.5.0)

Ratatui leaves input to crossterm; we need our own layer. This phase also adds the second real
platform, which proves that the backend and event protocols do not leak terminal assumptions.

- Core: one event representation for every backend: `key-event` (code, modifiers, kind),
  `mouse-event`, `resize-event`, `paste-event`, `focus-event`; event source protocol with
  non-blocking reads and a timeout (`poll-event`, `read-event`).
- Core: escape sequence parser (keys, modifiers, optional kitty protocol, SGR mouse, bracketed
  paste, focus), pure Lisp over a character stream.
- `tuilisp-ansi`: Unix input (raw stdin, resize through `SIGWINCH`) and Windows input
  (`ReadConsoleInputW`: keys, mouse, resize).
- `tuilisp-mezzano`: a native backend that draws cells into a Mezzano window with its fonts
  (no escape sequences) and turns compositor events (keys, mouse, window resize) into our events.
  Check that Mezzano's fonts agree with our width tables for wide characters.
- A minimal application loop example (a counter driven by keys).

**Done when:** the interactive example responds to the keyboard, the mouse and resizing on Windows,
Linux and Mezzano (run in QEMU).

**Status:** done. The event types, the escape sequence parser, the Unix and Windows input sources,
the `tuilisp-mezzano` backend (a native window with Mezzano's fonts) and the counter example are in.
The core and its whole test suite also pass inside Mezzano (QEMU). The Unix input
path is checked on Linux (WSL) through a real pseudo-terminal (`tools/pty/drive.py`): keys, modifiers,
UTF-8, mouse, paste, focus, a lone Escape and resizing. Not verified: macOS, real wheel events on
Mezzano, and emoji widths on Mezzano (its fonts have no emoji glyphs, so they draw as boxes).

## Phase 6 — Layout (v0.6.0) — the riskiest part

- `constraint`: `min`, `max`, `length`, `percentage`, `ratio`, `fill`.
- `layout`: direction, margins, `spacing` (including negative/overlapping), `flex` (`:start`, `:end`,
  `:center`, `:space-between`, `:space-around`, `:space-evenly`, `:legacy`).
- Our own Cassowary solver (a port of `kasuari`): variables, constraints with strengths, incremental
  dual simplex. Tested on its own before it is wired in.
- Rounding to cells exactly as Ratatui does; `split` and `split-with-spacers`.
- LRU cache of layout results.
- Helpers: `rect-centered`, `layout-areas` (to use with `destructuring-bind`).

**Done when:** Ratatui's full layout test suite (679 parameterised cases) yields the same rectangles.

**Status:** done. `cassowary` is a port of `kasuari` 0.4.13 and `layout` passes all 679 cases of `layout.rs`
with identical rectangles. Only SBCL was run locally; CI covers CCL and ECL.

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

- Rendering of `span`, `line` and `text` (with the tests left over from phases 2 and 3: the `widget`
  modules and `Cell::merge_symbol`).

**Done when:** the `Block` and `Paragraph` tests are ported; a demo with panels and scrolling long text.

**Status:** done. `block`, `paragraph`, `reflow`, `clear`, `fill`, the shadow and the `symbols` (with
border merging) are ported with their tests, and `examples/panels.lisp` is the demo. Only SBCL was run
locally; CI covers CCL and ECL.

## Phase 8 — Data widgets (v0.8.0)

- `list` + `list-state` (selection, scrolling, highlight symbol, direction).
- `table` + `table-state` (rows, cells, header/footer, widths from constraints, row, column and cell
  selection).
- `tabs`, `scrollbar` + `scrollbar-state`, `gauge`, `line-gauge`, `sparkline`, `bar-chart`
  (groups, horizontal and vertical bars).

**Done when:** each widget's tests are ported; a tabbed demo shows them all.

**Status:** done. `list`, `table`, `tabs`, `scrollbar`, `gauge`, `line-gauge`, `sparkline` and
`bar-chart` are ported with their tests, and `examples/data-widgets.lisp` is the tabbed demo (it was
compiled and rendered into a buffer; it was not run on an interactive terminal). Only SBCL was run
locally; CI covers CCL and ECL.

## Phase 9 — Graphics (v0.9.0)

- `canvas` with markers (braille, half block, block, dot, bar, pixel) and layers.
- Shapes: `line`, `rectangle`, `circle`, `points`, `map` (world map data in a separate file).
- `chart`: axes with labels and bounds, several `dataset`s (line, scatter, bar), positionable legend.
- Monthly `calendar` with per-date styles (dates computed in-house or with `local-time`).

**Done when:** the tests are ported; a live graphics demo (animated sine wave, world map).

**Status:** done. `canvas` (markers `:dot`, `:block`, `:bar`, `:braille`, `:half-block`, `:quadrant`,
`:sextant`, `:octant` and `(:custom char)`, layers, labels), the shapes `points`, `canvas-line`,
`filled-line`, `rectangle`, `circle` and `world-map` (data generated from Ratatui's by
`scripts/gen-world-data.py`), `chart` (axes, four graph types, legend positions and constraints) and
the `monthly` calendar are ported with their tests. Dates come from a small civil-calendar module
(`src/date.lisp`), so there is no dependency. `examples/graphics.lisp` is the animated demo (it was
compiled and rendered into a buffer; it was not run on an interactive terminal), and
`scripts/perf-graphics.lisp` prints render timings. Only SBCL was run locally; CI covers CCL and ECL.

## Phase 10 — Idiomatic API and REPL development (v0.10.0)

What Lisp brings that Rust does not:

- Declarative macros: `define-widget`, a layout DSL
  (`(with-layout (:vertical (:length 3) (:fill 1)) (header body) …)`), `with-styles`.
- Hot reloading: redefine a drawing function in the REPL and see the change without restarting the
  application (terminal in its own thread, works with SLIME/Sly).
- An optional application pattern (state + `update` + `view`, Elm style) on top of the core.
- Our own conditions and restarts (`terminal-too-small`, `restore-terminal`) instead of panics.

**Done when:** the demos rewritten with the idiomatic API are clearly shorter than their Rust versions.

**Status:** done. Core (portable): `with-layout`, `compose-style` / `with-styles` / `define-style` /
`styled`, `define-widget`, the application protocol (`app-init`, `app-update`, `app-view`,
`app-minimum-size`, `app-subscriptions`) with `define-app` and `key-case`, and the conditions
`terminal-too-small` and `widget-render-error` with their restarts. New system `tuilisp-app`
(threads, Bordeaux-Threads): `run-app`, `start-app`, `stop-app`, `app-send`, `app-redraw`,
`with-app-state`, `inspect-app`, a registry (`*current-app*`), error policies, and hot reloading of the
view, update methods, classes, widgets and styles of a running application, tested headless and in a
Linux pseudo-terminal. `examples/counter-idiomatic.lisp` (53 lines against 86) and
`examples/data-widgets-idiomatic.lisp` (112 against 144) are the rewrites. The workflow and the honest
list of what does not reload are in `docs/repl-development.md`. Only SBCL was run (Windows and Linux);
`tuilisp-app` is not in CI; an interactive session in Windows Terminal, the Swank and Slynk hooks, and
CCL and ECL for `tuilisp-app` were not run.

## Phase 11 — Polish and 1.0 (v1.0.0)

- Performance: profile with `sb-sprof`, cut allocation in `buffer-diff` and the ANSI flush, type
  declarations on the hot path. Target: 60 fps on a 200×60 terminal.
- Portability: the test suite passes on SBCL, CCL and ECL in CI and on Mezzano (in QEMU) for the
  release; the core still has no implementation-specific code and no dependencies.
- API review: every exported symbol documented, the names settled, deprecation policy written down.
- Documentation: reference manual, tutorial (the counter, a to-do list), a "from Ratatui to TUILISP" guide.
- Gallery of examples ported from Ratatui (demo, demo2, gauge, table, chart, canvas, inline, popup…).
- Publish on Quicklisp and ocicl.

**Progress:** the documentation items are done. Every exported symbol of `tuilisp`, `tuilisp-ansi` and
`tuilisp-app` has a docstring (`scripts/check-docs.lisp` lists what is missing, and a test in the core
suite fails if an exported function, macro, generic function, class or variable of `tuilisp` lacks one).
The reference manual (`docs/reference.md`, generated by `scripts/gen-reference.lisp`), the tutorial
(`docs/tutorial.md` with `examples/todo.lisp`), the guide from Ratatui (`docs/from-ratatui.md`), the
API policy with the deprecation policy (`docs/api-policy.md`) and the installation page
(`docs/install.md`) are written, and the README links them. The performance item is done on SBCL:
`scripts/bench-pipeline.lisp` times the pipeline, `scripts/profile-pipeline.lisp` (sb-sprof) and
`scripts/soak-pipeline.lisp` (flat memory over 12,000 frames) are SBCL-only, `buffer-diff`, the ANSI
writer, the string writer of the buffer and the stores of colors in cells were rewritten in portable
code and are checked against their plain versions by randomized tests (`tests/performance.lisp`). A
200×60 frame takes 0.3 ms when little changes and 0.9 ms when every cell does (before: 1.9 and 3.7 ms), against
the 16.7 ms of 60 fps; the numbers, the profiles, what was dropped and what limits remain (the speed
of the console, the list protocol of `backend-draw`) are in `docs/performance.md`. CCL was run once;
ECL and Mezzano were not benchmarked. Still pending: the portability runs (CI on CCL and ECL, the suite on
Mezzano), the API review of the names, and publication on Quicklisp and ocicl. The example gallery is
written: ten examples ported from Ratatui (popup, gauges, table, scrollbar, chart, canvas, flex, demo,
calendar, inline) in `examples/gallery/` with an index (`examples/gallery/README.md`), each loaded and driven
headlessly on the test backend by `tests/gallery.lisp` (in the tests of `tuilisp-app`). Their live
terminal behaviour was not looked at on a real terminal or a pseudo-terminal, only as cells of the test
backend, on SBCL.

**Done when:** version 1.0.0 is tagged and published.

---

# After 1.0

The agent interface is an integration that shows what the library can do. It is optional and lives
in separate systems; the core does not depend on it.

## Phase 12 — JSON and JSON-RPC (v1.1.0)

First step of the agent interface (phases 12 to 15), a flagship application built on the finished library, so it comes after 1.0. The agent systems live beside the core, never
inside it: the core stays portable and dependency-free. Everything here goes in the new system
`tuilisp-agent`, which may use threads and processes.

- A small, strict JSON reader and writer in pure Common Lisp (RFC 8259: Unicode escapes, surrogate
  pairs, numbers, nesting limits, no dependency).
- JSON-RPC 2.0 over any character stream: requests, notifications, responses, errors, ids, batching
  not needed. Newline-delimited and `Content-Length` framing.
- Pluggable transports: in-memory (tests), pipes to a child process (`tuilisp-agent`, SBCL/CCL/ECL),
  and a WebSocket-free local socket where the implementation has one.

**Done when:** a round-trip test suite for JSON passes, and two connections wired back to back
exchange requests, notifications and errors.

## Phase 13 — Agent Client Protocol client (v1.2.0)

Why ACP: [Autolith](https://github.com/lambda-symbolics/autolith) (a Common Lisp agent that lives in a
live image) and many other coding agents already speak the [Agent Client Protocol](https://agentclientprotocol.com)
(JSON-RPC over stdio, `autolith acp`). Writing one ACP client gives TUILISP a front end for all of them,
with **no fork** of any agent. If a framework ever needs a hook we send it upstream instead.

- `initialize`, `session/new`, `session/load`, `session/prompt`, `session/cancel`.
- Incoming `session/update` notifications: message chunks, thoughts, tool calls and their updates, plans.
- Agent-to-client requests: `session/request_permission` (approvals), file read/write, terminals.
- A scripted fake agent for tests (replays recorded exchanges), so no network or API key is needed.

**Done when:** the client drives the fake agent through a full session (prompt, streamed answer, tool
call, permission request, cancel) and the same code handshakes with `autolith acp` when it is installed.

## Phase 14 — Chat interface (v1.3.0)

Uses the widgets of phases 7 to 10 and the 1.0 API.

- A conversation model independent of the protocol (turns, streamed text, thoughts, tool calls,
  plans, permission requests), so other adapters can reuse the interface.
- Widgets: scrolling transcript with light Markdown (headings, code fences, lists, emphasis), tool
  call panels that fold and unfold, a plan checklist, a permission dialog, a multi-line input editor
  (history, paste, cursor movement), a status bar (model, mode, busy indicator).
- Layout and key bindings in the application pattern of phase 10; mouse wheel scrolling.

**Done when:** the chat runs against the fake agent in a pseudo-terminal test and in Windows Terminal.

## Phase 15 — Adapters and examples (v1.4.0)

- `examples/agent-chat.lisp`: connect to any ACP agent by command line (`autolith acp` by default).
- Autolith specifics: channel and session ids, resuming a conversation, the approval modes
  (`ask`, `auto`, `sandboxed`, `full-access`), working directory, MCP servers.
- In-process adapter for Common Lisp LLM frameworks that do not speak ACP (for example Mark Watson's
  `cl-llm-agent`): a generic function protocol (`submit`, event stream, `cancel`) so a framework only
  needs to implement a few methods to get the chat interface.
- Documentation: how to put TUILISP in front of a new agent.

**Done when:** the interface works against Autolith (handshake and a prompt, if the user has a
provider configured) and against an in-process adapter, and the guide explains both.

## Main risks

1. **Layout solver (phase 6).** Matching Ratatui's rounding exactly needs a faithful Cassowary.
   Mitigation: port the tests first and work against them.
2. **Portability and Mezzano.** Anything implementation-specific in the core would lock out Mezzano.
   Mitigation: the portability rule above, CCL and ECL in CI, and a Mezzano run per release.
3. **Windows console (phases 4 and 5).** Raw mode, events and resizing behave differently from Unix.
   Mitigation: test on Windows from day one and run CI on both platforms.
4. **Character width.** Emoji and ZWJ sequences vary between terminals. Mitigation: follow
   `unicode-width`'s rules exactly so we match Ratatui.
5. **Diff and flush performance** with a lot of consing. Mitigation: measure from phase 4 on.

## Dependency order

```
0 → 1 → 2 → 3 → 4 → 5
              ↘ 6 → 7 → 8 → 9 → 10 → 11 (1.0) → 12 → 13 → 14 → 15
```

Phases 4–5 (terminal and input) and phase 6 (layout) depend only on the buffer, so they can move
forward in parallel.
