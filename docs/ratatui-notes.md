# Ratatui study notes

Reference: **Ratatui v0.30.2**, tag `ratatui-v0.30.2` (June 2026), with `ratatui-core` 0.1.2 and
`ratatui-widgets` 0.3.2. To get a local copy for reading (it is gitignored):

```sh
git clone --depth 1 --branch ratatui-v0.30.2 https://github.com/ratatui/ratatui.git .ref/ratatui
```

## Crate structure (since 0.30)

Since 0.30, Ratatui is a workspace of crates instead of a single crate:

- `ratatui-core`: widget traits, text, buffer, layout, style, symbols, terminal. **This is what
  phases 1–6 port.**
- `ratatui-widgets`: the built-in widgets. Phases 7–9.
- `ratatui-crossterm`, `ratatui-termion`, `ratatui-termwiz`, `ratatui-termina`: backends. Our
  `backend-ansi` replaces them (phase 4).
- `ratatui-macros`: declarative macros. Our phase 10 covers the same ground in Lisp.
- `ratatui`: re-exports everything, plus the experimental `WidgetRef` / `StatefulWidgetRef`.

Size: about 55,000 lines of Rust in `ratatui-core` + `ratatui-widgets`, of which 6,300 are the world
map data (`canvas/world.rs`).

## External dependencies we have to replace

| Crate | Used for | TUILISP plan |
|---|---|---|
| `kasuari` 0.4 | Cassowary constraint solver (layout) | Port it (`cassowary` module, phase 6) |
| `lru` | Layout cache (thread-local `LruCache<(Rect, Layout), …>`) | Small in-house LRU |
| `unicode-width` ≥ 0.2 | Column width of characters | Table generated from Unicode data (phase 2) |
| `unicode-segmentation` | Grapheme clusters | `sb-unicode:graphemes` on SBCL |
| `unicode-truncate` | Truncating/padding to a width | In-house (phase 2) |
| `line-clipping` | Clipping lines in `canvas` | In-house (Cohen–Sutherland, phase 9) |
| `time` | `calendar` widget | In-house or `local-time` (phase 9) |
| `palette` | Optional colour conversions | Not needed for 1.0 |
| `compact_str`, `itertools`, `strum`, `instability` | Rust conveniences | Not needed |

Note: Ratatui is careful about the `unicode-width` version (issue #1271), because widths changed
between versions. Our width table must reproduce what Ratatui v0.30.2 gets.

## Files per phase

"Tests" counts test functions (`#[test]` / `#[rstest]`); "cases" counts extra parameterised
`#[case]` lines, each an extra test case to port.

### Phase 1 — geometry and style (`ratatui-core`)

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `layout/rect.rs`, `rect/iter.rs`, `rect/ops.rs` | 1,606 | 58 | 53 |
| `layout/position.rs`, `size.rs`, `margin.rs`, `offset.rs` | 563 | 21 | 0 |
| `layout/alignment.rs`, `direction.rs` | 152 | 7 | 0 |
| `style.rs` | 1,069 | 20 | 77 |
| `style/color.rs` | 788 | 13 | 36 |
| `style/stylize.rs` | 668 | 15 | 57 |
| `style/palette/*` | 1,267 | 0 | 0 |
| `style/anstyle.rs`, `palette_conversion.rs` | 443 | 16 | 0 |

`anstyle.rs` and `palette_conversion.rs` only convert to/from other Rust crates: skip them.

### Phase 2 — text (`ratatui-core`)

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `text/span.rs` | 904 | 37 | 9 |
| `text/line.rs` | 1,729 | 65 | 74 |
| `text/text.rs` | 1,495 | 60 | 22 |
| `text/grapheme.rs`, `text/masked.rs` | 233 | 11 | 0 |

### Phase 3 — buffer (`ratatui-core`)

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `buffer/buffer.rs` | 1,582 | 45 | 40 |
| `buffer/cell.rs`, `cell_width.rs` | 618 | 25 | 0 |
| `buffer/diff.rs` | 585 | 18 | 0 |
| `buffer/assert.rs` | 71 | 3 | 0 |

### Phase 4 — terminal and backends

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `backend.rs` (the trait) | 433 | 2 | 0 |
| `backend/test.rs` (`TestBackend`) | 1,089 | 33 | 41 |
| `terminal.rs` + `terminal/*` (buffers, cursor, frame, init, inline, render, resize, viewport) | 3,953 | 52 | 0 |
| `ratatui-crossterm/src/lib.rs` (model for `backend-ansi`) | 1,171 | 8 | 0 |

`terminal/inline.rs` (929 lines) is the inline viewport and `insert_before`: the trickiest part of
the terminal.

### Phase 6 — layout (`ratatui-core`)

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `layout/layout.rs` | 2,926 | 45 | **780** |
| `layout/constraint.rs`, `flex.rs` | 738 | 9 | 0 |
| `kasuari` (external crate) | — | — | — |

The 780 parameterised cases in `layout.rs` are the acceptance test for phase 6.

### Phase 7 — widget protocol and base widgets

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `ratatui-core/src/widgets/*` | 376 | 9 | 0 |
| `ratatui/src/widgets/widget_ref.rs`, `stateful_widget_ref.rs` | 438 | 13 | 0 |
| `ratatui-core/src/symbols/*` (border, line, marker, merge…) | 2,023 | 30 | 0 |
| `block.rs`, `block/padding.rs`, `block/shadow.rs`, `borders.rs` | 3,348 | 83 | 112 |
| `paragraph.rs`, `reflow.rs` | 2,067 | 59 | 4 |
| `clear.rs`, `fill.rs` | 306 | 10 | 0 |

### Phase 8 — data widgets (`ratatui-widgets`)

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `list.rs`, `list/*` | 2,639 | 63 | 24 |
| `table.rs`, `table/*` | 4,130 | 95 | 61 |
| `tabs.rs` | 805 | 25 | 0 |
| `scrollbar.rs` | 1,219 | 26 | 202 |
| `gauge.rs` (Gauge and LineGauge) | 623 | 14 | 0 |
| `sparkline.rs` | 751 | 23 | 0 |
| `barchart.rs`, `barchart/*` | 2,068 | 45 | 6 |

### Phase 9 — graphics (`ratatui-widgets`)

| File | Lines | Tests | Cases |
|---|---:|---:|---:|
| `canvas.rs`, `canvas/*` (except `world.rs`) | 2,381 | 19 | 61 |
| `canvas/world.rs` (map data) | 6,298 | 0 | 0 |
| `chart.rs` | 1,705 | 21 | 14 |
| `calendar.rs` | 458 | 8 | 0 |

### Optional

`logo.rs` and `mascot.rs` (Ratatui's logo and mascot as widgets) are Ratatui branding: we do **not**
port them.

## Examples to port (phase 11)

`examples/apps` in the reference checkout: `hello-world`, `minimal`, `demo`, `demo2`, `inline`,
`popup`, `user-input`, `input-form`, `todo-list`, `table`, `scrollbar`, `gauge`, `chart`, `canvas`,
`calendar-explorer`, `colors-rgb`, `color-explorer`, `modifiers`, `flex`, `constraints`,
`constraint-explorer`, `mouse-drawing`, `custom-widget`, `panic`, `hyperlink`, `weather`,
`volatility-surface`. Skip the ones about Rust ecosystem integration (`async-github`, `tracing`).

## Porting decisions

Choices made while porting, so later phases stay consistent.

### Phase 1 — geometry and style

- **Names.** Ratatui's `Position` is `pos` (`position` is a standard Common Lisp function).
  `Size`, `Margin`, `Offset` and `Rect` keep their names: `size`, `margin`, `offset`, `rect`.
  Constructors have the type's name: `(rect 1 2 3 4)`, `(pos 1 2)`.
- **Values are immutable** structures with read-only slots; operations return new values.
  Compare them with `equalp`.
- **Saturating u16 arithmetic** exactly as in Ratatui 0.30: `(rect x y w h)` truncates the size
  so that the rect stays inside 0–65535, and offsets clamp instead of overflowing.
- **Operators become named functions**: `Rect + Offset` is `rect-offset`, `Rect - Offset` is
  `rect-subtract-offset` (likewise `pos-offset`, `pos-subtract-offset`), `-offset` is `offset-negate`.
- **Iterators become lists** (`rect-rows`, `rect-columns`, `rect-positions`); iterating backwards is
  `reverse`. `do-rect-positions` walks positions without consing.
- **Display vs Debug.** `princ` gives Ratatui's `Display` text (`"3x4+1+2"`); `prin1` gives an
  unreadable `#<RECT 3x4+1+2>`.
- **Alignment and direction** are keywords: `:left`/`:center`/`:right`, `:top`/`:center`/`:bottom`,
  `:horizontal`/`:vertical`.
- **Colors** are keywords for the named colors (`:dark-gray`), `(rgb r g b)` and `(indexed i)`.
  `color-string` is Ratatui's `Display`; `parse-color` its `FromStr` (returns `nil` on failure);
  `ensure-color` accepts any designator (string, `(r g b)` list or vector) and signals
  `color-parse-error`.
- **Modifiers** are integer bit masks with the same bits as Ratatui, built from keywords with
  `(modifier :bold :italic)`. Wherever a modifier is expected, a keyword or a list also works.
- **Styles** are made with `(style :fg :red :add-modifier '(:bold :italic))`. `style-form` gives the
  form that rebuilds a style; it replaces Ratatui's `Debug` output in the tests.
  `ensure-style` plays the role of the `From<...> for Style` conversions.
- **Stylize** is two generic functions, `style-of` and `restyle`; every shorthand (`fg`, `bg`,
  `bold`, `not-bold`, `red`, `on-red`, `reset-style`…) works on anything that has methods for
  them. The styled object comes **first**: `(fg x :red)`, `(add-modifier x :bold :italic)`.
  `reset` is named `reset-style` to avoid a too generic name.
- **Palettes**: `(tailwind :slate 500)` and `(material :red :a200)`, generated from Ratatui's source
  by `scripts/gen-palettes.py`.
- **Not ported**: HSL/HSLuv conversions (Ratatui's optional `palette` feature), `anstyle`
  conversions and serde.
- **Waiting for later phases**: the `Stylize` tests on strings, numbers and characters (they produce
  spans, phase 2) and the `Rect` tests that use `Layout` (`centered`, `layout`, phase 6).
