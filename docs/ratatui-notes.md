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
| `layout/layout.rs` | 2,926 | 45 | **679** |
| `layout/constraint.rs`, `flex.rs` | 738 | 9 | 0 |
| `kasuari` (external crate) | — | — | — |

The 679 parameterised cases in `layout.rs` are the acceptance test for phase 6. (The "780" that counting
`#[case` gives also includes the 101 `#[case]` parameter attributes of the test functions.)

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

### Phase 2 — Unicode and text

- **Portability rule.** The core library (`src/`, system `tuilisp`) is portable ANSI Common Lisp
  with no dependencies, so that it also runs on Mezzano, CCL and ECL. No `sb-*` packages, no
  implementation reader conditionals, no implementation-specific character names; unusual
  characters are built with `code-char`. FiveAM stays test-only. Unicode data therefore comes from
  generated tables, never from the Lisp implementation.
- **Printing is implementation independent.** `print-unreadable-object` with `:type t` prints the
  type name in lowercase on ECL, so every `print-object` method uses the internal macro
  `with-debug-output` (`src/utils.lisp`), which writes `#<TYPE ` and `>` itself with an uppercase
  name, and binds `*print-case*`, `*print-pretty*`, `*print-base*`, `*package*` and the other
  printer variables around its body, so `~S` output (`:FG`, `'(:BOLD :ITALIC)`) never depends on
  what the user has set.
- **Floats** (`float-display-string`) no longer use the implementation's float printer: CCL prints
  1.5e10 as a single-float as `1.5000001e10`. The shortest round-trip digits are generated by the
  free-format algorithm of Steele & White / Burger & Dybvig in exact integer arithmetic, from
  `integer-decode-float`, with the half-size gap below powers of two and denormals handled and
  boundaries inclusive when the mantissa is even. An exact tie between two shortest candidates
  rounds up, as Rust does (Python's `repr` rounds to even, so they differ in about 0.1% of random
  doubles; checked against `rustc` on 200,000 doubles and single-floats: no difference). Zero
  prints `0` or `-0`. Infinities and NaNs cannot be detected portably and are not supported.
- **Widths** (`src/unicode.lisp`, `src/unicode-width-data.lisp`). `char-width` is
  `UnicodeWidthChar::width` (`nil` for control characters) and `string-width` is
  `UnicodeWidthStr::width`, the non-CJK variants Ratatui calls (Unicode 17.0, unicode-width
  0.2.2). The tables are generated by `scripts/gen-unicode-width.py` from the crate's `tables.rs`
  (same three-level lookup, plus sorted range tables for the emoji and ligature rules). The scan
  of `str_width` (state machine over a string from its end) is ported line by line. Control
  characters inside a string count as 1, CR before LF as 0, exactly as in the crate. `width_cjk`
  is not ported.
- **Graphemes.** `string-graphemes` returns the extended grapheme clusters as a list of strings. It
  is our own UAX #29 implementation with the rules of unicode-segmentation 1.13.3 (GB3-GB13 with
  GB9c Indic conjuncts and GB11 emoji ZWJ), using tables generated by
  `scripts/gen-grapheme-data.py` (Grapheme_Cluster_Break with Extended_Pictographic and
  InCB=Consonant folded in, InCB=Extend, InCB=Linker; Hangul syllables are computed). We checked it
  against the Rust crates, built as an oracle: widths for every code point and widths and clusters
  for 130,000 random strings built from emoji, ZWJ, variation selector, Indic, Arabic, Khmer, tag
  and combining characters all agree. (`sb-unicode:graphemes` was tried first and differs on GB9c
  without a leading consonant and on new characters, which is why it is not used.)
- **Truncation and padding** (`truncate-string`, `truncate-string-start`,
  `truncate-string-centered`, `truncate-string-aligned`, `pad-string`) are ports of
  unicode-truncate 2.0.1, returning the string and its width as two values. Alignment is
  `:left`/`:center`/`:right`.
- **Types.** `span`, `line`, `text`, `styled-grapheme` and `masked` are immutable structures.
  Constructors: `(span content &optional style)`, `(line designator &key style alignment)`,
  `(text designator &key style alignment)`, `(styled-grapheme symbol &optional style)`,
  `(masked string mask-char)`. `(line nil)` and `(text nil)` are the empty values; `(span "")` is
  the default span. `Line::raw`, `Line::styled` and `Line::from` are all `line`; likewise for text.
- **Designators** replace the `From` impls: `ensure-span` (span, string, masked), `ensure-line`
  (line, span, string, list of span designators), `ensure-text` (text, line, span, string, masked,
  list of line designators). `to-span`, `to-line`, `to-text` are the `ToSpan`/`ToLine`/`ToText`
  blanket impls: they print any object with `display-string` (Rust's Display: floats without an
  exponent, `1.0d10` is `"10000000000"`). Strings, characters and numbers have `style-of` and
  `restyle` methods, so `(red "hello")` is a span.
- **Equality.** `equalp` compares strings without regard to case, so spans, lines and texts are
  compared with `span=`, `line=`, `text=` and `styled-grapheme=`.
- **No mutation.** Rust's `push_span`, `+`, `+=` and `extend` return new values:
  `line-push-span` (also `Line + Span`), `line-extend`, `span-add` (`Span + Span`),
  `line-add-line` (`Line + Line`), `text-push-line` (`Text + Line`), `text-push-span`,
  `text-extend`, `text-add-text`. Use `setf` to emulate `+=`. Builders: `line-with-spans`,
  `span-with-content`, `restyle` (Rust's `.style(s)`), `with-alignment` (`.alignment(a)`);
  `left-aligned`, `centered`, `right-aligned` work on spans (which become lines), lines and texts.
- **Display and Debug.** `princ` is Display (a span drops its line breaks, a text joins lines with
  newlines). `prin1` is an unreadable `#<SPAN ...>`. Debug text is replaced by `span-form`,
  `line-form` and `text-form`, forms that rebuild the value, as `style-form` does.
  A masked string prints its masked value with `princ` and its underlying string with `prin1`.
- **Rust line splitting.** `Line::raw` and `Text::raw` split with `str::lines` rules (LF or CR LF;
  no empty piece after a final newline), so `(line "")` has no spans and `(text "")` has one empty
  line.
- **Style protocol.** `patch-style` became a generic function (the style method is unchanged), with
  methods for spans, lines and texts (Rust's `patch_style`). No public name from phase 1 changed.
- **Not ported / deferred.** The `widget` test modules (rendering into a `Buffer`) and
  `render_with_alignment` / `spans_after_width` wait for phase 7, where the `Widget` protocol is
  (`buffer/cell_width.rs`, halfwidth katakana marks, was ported in phase 3). Rust `format!` width/precision tests (`{span:.4}`), the
  `Debug` text and `debug_alternate`, `width_cjk`, `Cow` / `Into` / iterator trait tests (they
  collapse into list tests) and the `bool` case of `to_text` (Lisp has no boolean type) are not
  ported.

### Phase 3 — buffer

- **Files.** `src/cell.lisp` (`cell.rs`, `cell_width.rs`), `src/buffer.lisp` (`buffer.rs`) and
  `src/diff.lisp` (`diff.rs`, `Buffer::diff`). The tests are in `tests/{cell,buffer,diff,assert}.lisp`.
- **Cells and buffers are mutable**, unlike the values of phases 1 and 2: a buffer holds thousands of
  cells and widgets change them in place. `cell-set-symbol`, `cell-set-fg`, `cell-set-style`... change
  the cell and return it, so calls nest; `(setf (cell-fg cell) ...)` works as well. `copy-cell` and
  `copy-buffer` are Rust's `Clone`. Compare with `cell=` and `buffer=` (`equalp` is wrong here: it ignores
  case in the symbols, and a cell without a symbol equals one with a space, as in Ratatui).
- **Names.** `(cell "a")` is `Cell::new` and `(cell)` is `Cell::default`/`EMPTY`; `(buffer area)` is
  `Buffer::empty`, `buffer-filled` is `Buffer::filled`, `buffer-from-lines` is `Buffer::with_lines` (it
  takes any list of line designators). `Cell::symbol` is `cell-symbol`, and a cell with no symbol
  shows a space. Rust's public fields are accessors: `cell-fg`, `cell-bg`, `cell-underline-color`,
  `cell-modifier`, `cell-diff-option`, `buffer-area`, `buffer-content` (a simple-vector, row by row).
- **Positions.** `buffer-cell` is `Buffer::cell` (`nil` outside the area) and `buffer-ref` is
  `buf[(x, y)]` (signals `buffer-index-error`, Rust's panic). Both, and the writing functions, take
  `x` and `y`; `buffer-cell` and `buffer-ref` also accept a `pos`. `buffer-index-of` and `buffer-pos-of`
  (two values) are global coordinates, offset by the area. The deprecated `get` and `get_mut` are not ported.
- **Diff options.** `CellDiffOption` is `:none`, `:skip`, `:always-update` or `(:forced-width n)`
  (type `diff-option`). The `skip` flag that 0.30.1 deprecated is kept, because the diff and the
  equality still honour it: `cell-skip` and `cell-set-skip`.
- **Cell width.** `string-cell-width` is `CellWidth for str`: a single ASCII character is one column,
  otherwise `string-width` plus one column for each halfwidth dakuten and handakuten (U+FF9E, U+FF9F),
  which `unicode-width` counts as zero. `cell-width` takes the forced width into account.
- **Writing text.** `buffer-set-stringn` follows Ratatui exactly: graphemes with a control character
  or zero width are skipped, a grapheme that does not fit stops the line, a wide grapheme goes in the
  first cell and the cells it covers are reset. `buffer-set-line` patches the style of the line with
  that of each span. It and `buffer-set-span` accept span and line designators. All return the end position
  as two values (`set_string`, which returns nothing in Rust, does too).
- **Diff.** `buffer-diff` returns a list of `(x y cell)` lists in drawing order, instead of the lazy
  iterator `BufferDiff` (`diff_iter`). The state machine is ported as is: forced widths, `:skip` and the
  `skip` flag, the extra column of emoji with a variation selector (VS16), and the trailing cells that
  are redrawn when a wide character with a background or a visible modifier is replaced by narrower
  content. Mismatched x, y or width signals an error; different heights compare the shared rows.
- **Debug output.** `buffer-debug-string` is the `Debug` of a buffer (area, text with the cells hidden by
  wide characters, and the style changes) with Lisp values: colors as `color-string`, areas as `princ`
  of a rect. `prin1` of a buffer is only `#<BUFFER 5x2+3+4>`; a cell prints its non-default fields.
- **Test helpers.** `assert-buffer=` (in `tests/assert.lisp`) replaces `assert_buffer_eq!`, which Ratatui
  deprecated in favour of comparing the debug output: when the buffers differ it reports both with
  `buffer-debug-string` and lists the changed cells from `buffer-diff`. `buffer-mismatch` returns
  the text, or `nil`. Test strings with non-ASCII characters are built with `u`, as in phase 2.
- **Not ported.** `Cell::merge_symbol` (needs `symbols::merge`, phase 7), `Buffer::get`/`get_mut`
  (deprecated), the `serde` support, `Hash`, and the tests of the `widget` modules of `span.rs`,
  `line.rs` and `text.rs`, which render through the `Widget` trait (phase 7, with
  `render_with_alignment` and `spans_after_width`). `diff_iter` is `buffer-diff`.
- **Extra tests** that Ratatui does not have: `buffer-set-line` and `buffer-set-span` return values and
  styles, `buffer-resize`, `buffer-reset`, `buffer-filled` and `copy-buffer` independence, `buffer=`,
  different heights in a diff, `cell-set-diff-option` type checks and the "unexpected way" branch of
  `assert-buffer=`.

### Phase 6 � layout

- **Files.** `src/cassowary.lisp` (the `kasuari` 0.4.13 solver) and `src/layout.lisp` (`constraint.rs`,
  `flex.rs`, `layout.rs` and the layout methods of `rect.rs`). The tests are in `tests/cassowary.lisp`,
  `tests/layout.lisp` and the end of `tests/geometry.lisp`. All 679 `#[case]` lines of `layout.rs`
  are lists in `tests/layout.lisp`, in source order, and all of them give the same rects as Ratatui.
- **Cassowary is a faithful port**, not a different solver: the same tableau rows, the same symbol
  kinds (external, slack, error, dummy), the same dual simplex, the same epsilon (`1d-8`) and the same
  `double-float` arithmetic. Strengths are doubles (`+strength-required+` and friends, `strength`
  clamps, `strength-mul` and `strength-div` are `Strength::mul_f64` and `div_f64`). Expressions keep
  their terms unmerged and in order, like kasuari's. Constraints are made with
  `(constrain lhs :le|:eq|:ge rhs strength)`, which stands for ``lhs |EQ(strength)| rhs``; numbers,
  `solver-variable`s, `linear-term`s and `linear-expression`s mix freely in `linear+`, `linear-`,
  `linear*`, `linear/` and `linear-neg`. The solver is `make-solver` with `solver-add-constraint`,
  `solver-remove-constraint`, `solver-add-edit-variable`, `solver-suggest-value`,
  `solver-fetch-changes` (a list of `(variable . value)`) and `solver-value`; the `Result` errors are
  conditions under `solver-error`.
- **Iteration order.** kasuari keeps its rows in a `HashMap`, whose order Rust randomises, and its
  results (and Ratatui's tests) do not depend on it. Here the order is whatever the Lisp hash tables
  give, which is deterministic in practice. Ties between equal ratios are therefore broken in
  insertion order, not randomly.
- **Constraints are lists headed by a keyword**: `(:min 3)`, `(:max 3)`, `(:length 3)`,
  `(:percentage 50)`, `(:ratio 1 2)`, `(:fill 1)`. They are plain data, so `equal` compares them and
  they can be quoted in a test. `constraint-min`, `constraint-length`... build and check them (`min`,
  `max`, `length` and `fill` are CL functions, so those names are not used), `ensure-constraint` accepts a
  bare integer as `(:length n)` (`From<u16>`), and `constraint-string` is `Display`
  (`Percentage(50)`). `constraints-from-lengths`, `-ratios`, `-percentages`, `-maxes`, `-mins` and
  `-fills` are the `from_*` helpers. `Constraint::default()` is `(constraint-default)` and
  `Constraint::apply` (deprecated since 0.26) is not ported.
- **Flex and spacing.** `flex` is the type `(member :legacy :start :end :center :space-between
  :space-evenly :space-around)`; `:start` is the default. Spacing is an integer, negative for
  `Spacing::Overlap`, clamped to the `i16` range like `From<i32>`; `(:space n)` and `(:overlap n)` are
  the explicit forms and what `layout-spacing` returns.
- **A layout is an immutable structure**: `(layout direction constraints &key margin
  horizontal-margin vertical-margin flex spacing)`, with `layout-vertical` and `layout-horizontal` for
  `Layout::vertical`/`horizontal`, `layout-default` for `Layout::default`, and `layout-with` to copy a
  layout with some parts replaced (the builder methods `direction`, `constraints`, `margin`,
  `horizontal_margin`, `vertical_margin`, `flex` and `spacing`). Compare with `equalp`.
- **Splitting.** `(split layout area)` returns the list of segments and `split-with-spacers` returns
  segments and spacers as two values. `layout-areas` is `Layout::areas` for `destructuring-bind`; give it a
  count to get Rust's panic (an `error` reading "invalid number of rects: expected N, found M")
  when the layout produces another number, or use `layout-try-areas` for `try_areas`, which returns `nil`.
  `layout-spacers` is `Layout::spacers`. Rounding is Ratatui's: the problem is solved in hundredths of a
  cell, then each coordinate is rounded half away from zero, divided by 100, rounded again and clamped
  to the `u16` range. `Min` wraps above 32767 (Rust casts `u16` to `i16`), as Ratatui does.
- **Layout cache.** Results are cached in a small least-recently-used cache keyed on the area and the
  whole layout, 500 entries by default (`+default-layout-cache-size+`). `(layout-cache-size)` and
  `(setf (layout-cache-size) n)` replace `Layout::init_cache`; zero turns the cache off, and shrinking it
  evicts the oldest results. `clear-layout-cache` empties it. The cache is a global that is not thread
  safe, and callers get fresh lists, so modifying a result never changes the cache.
- **Rect methods.** `rect-centered-horizontally`, `rect-centered-vertically` and `rect-centered` take
  constraints (`centered` itself is already the text alignment keyword function). `rect-layout`
  is `Rect::layout` and `layout_vec` (a list is both an array and a vector here) and `rect-try-layout`
  is `try_layout`.
- **Extra tests** that Ratatui does not have: the expression operators, solver errors, `solver-reset`,
  edit variables, the cache (hits, eviction, being off, different layouts), margins, a vertical layout and
  the zero-denominator ratio.
- **Tests compare strings, not buffers.** `letters` in `tests/layout.lisp` produces the one-line string
  that Ratatui renders into a `Buffer`, because `Text::render` arrives only in phase 7 (the tests of that phase render into buffers).

## Phase 7 decisions

- **Names that clash with Common Lisp.** `Block`, `Fill`, `Clear` and `Shadow` are `block-widget`,
  `fill-widget`, `clear-widget` and `shadow-widget`, built with `make-block`, `make-fill`,
  `make-clear` and the `shadow-*` constructors (`clear` is already a backend operation).
- **Protocol.** `render` and `render-stateful` are generic functions; strings, `span`, `line`, `text`
  and every widget have methods. Widgets are immutable, and `block-with` and `paragraph-with` return
  copies in place of Ratatui's consuming builder methods.
- **Enums are keywords.** Border types, merge strategies (`:replace`, `:exact`, `:fuzzy`), markers
  (or `(:custom char)`), wrap modes (`nil`, `:trim`, `:no-trim`) and shadow effects (`:overlay`, a
  string, or a function) are keywords, strings or functions; borders are a bit mask.
- **Shadow effects** are functions of the shadow area, the base area and the buffer, in place of the
  `CellEffect` trait; `dimmed` is one.
- **Reflow** reads its lines lazily from a list or a function, as Ratatui's iterators do, and is
  internal (not exported).
- **Tests** compare buffers. The merged-border fixtures of `block.rs` are in `tests/data/block/`.
- **Not ported:** the `WidgetRef` and `StatefulWidgetRef` traits (generic functions make them
  unnecessary) and Rust-only tests of trait bounds and `Debug` output.

## Phase 8 decisions

- **Names that clash with Common Lisp.** `List`, `Table` rows and cells, `Gauge` and the rest are
  `list-widget`, `list-item`, `table-cell` and `table-row` (`make-list-widget`, `make-table`,
  `make-tabs`, `make-scrollbar`, `make-gauge`, `make-line-gauge`, `make-sparkline`, `make-bar`,
  `make-bar-group` and `make-bar-chart`). `...-with` functions return changed copies.
- **States are mutable structures** (`list-state`, `table-state`, `scrollbar-state`) whose accessors
  can be set with `setf`. `render` of a stateful widget uses a fresh default state.
- **Large data renders in time proportional to the visible rows.** Items and rows are converted
  when they are drawn, and the scroll window is computed in closed form instead of by walking from
  the offset; the tests compare it with a literal port of Ratatui's loops on random inputs. The
  table caches its column count. The bar chart and the sparkline only draw what fits, but look at
  all the values to find the maximum when no `max` is given.
- **`Table::new` takes the widths as a required argument**, as Ratatui does, and the deprecated
  `highlight_style` is `row-highlight-style` only.
- **Enums are keywords**: highlight spacing, scrollbar orientation, scroll direction, render
  direction. The strum `Display` and `FromStr` are `...-string` and `parse-...` functions.
- **Numbers.** Gauges keep the ratio as a double float. Rounding follows Rust: `f64::round` (half
  away from zero) for the gauge label and the filled width, and ties to even for the `{:3.0}` of
  the line gauge. Bar values are integers up to 2^64-1 and are scaled with integer arithmetic.
- **Cells outside the buffer are skipped** by the scrollbar and the bar chart, where Ratatui
  indexes the buffer and can panic.
- **Bar values** follow Ratatui in using the UTF-8 length of the text where it measures bytes.
- **Not ported:** the width_cjk tests of `Tabs` (the library has no CJK widths), the deprecated
  `LineGauge::gauge_style` and `line_set`, collect and `From` conversions of Rust collections (lists
  and vectors are accepted instead), the serde tests, and the `WidgetRef` and trait-object tests.
  The tests of `ratatui/tests/widgets_*.rs` are ported for gauge and bar chart by rendering into a
  buffer instead of a `Terminal` with a test backend.

## Phase 9 decisions

- **Names.** Ratatui's canvas `Line` is `canvas-line` (`line` is the text line) and `Map` is
  `world-map` (`map` is a Common Lisp function). `Monthly` is `monthly`; `Rectangle`, `Circle`,
  `Points`, `Canvas`, `Chart`, `Axis` and `Dataset` keep their names. Constructors are `make-...`,
  with `canvas-with`, `chart-with`, `axis-with`, `dataset-with` and `monthly-with` returning copies.
- **Enums are keywords**: `:scatter :line :bar :area` (graph types), `:top :top-right ...` (legend
  positions; `nil` hides the legend), map resolutions `:low` and `:high`, and the markers of phase 7.
  The strum `Display` and `FromStr` are `graph-type-string`, `parse-graph-type`,
  `map-resolution-string` and `parse-map-resolution`.
- **Shapes** are structures with a `draw-shape` method, and a plain function of the painter is a
  shape too. `Context` is `canvas-context` and `Painter` is `painter`; `Context::marker` is
  `canvas-context-set-marker`. The grids (`PatternGrid`, `CharGrid`, `HalfBlockGrid`) are internal.
  A layer keeps three vectors (symbols, foregrounds, backgrounds) instead of a vector of cells.
- **Numbers.** Coordinates and bounds are converted to double floats. `f64::round` is `rust-round`;
  `mul_add` in the circle is computed with exact rational arithmetic and rounded once, so that the
  circle gives the same dots as Ratatui. The Cohen-Sutherland clipping of `line_clipping` is ported
  from memory of the crate (it is not in the reference checkout), and the tests of the off-grid
  lines pass.
- **Data.** `Dataset` data and the points of a shape are stored as a vector of double floats with the
  X and Y of each point in turn, whatever list or vector of `(x y)` lists or `(x . y)` pairs was given.
  The world map is in `src/world-data.lisp`, generated by `scripts/gen-world-data.py` from
  `canvas/world.rs` (5,125 points in high resolution and 1,166 in low resolution; Ratatui's source
  names http://www.gnuplotting.org/plotting-the-world-revisited as the origin).
- **Cells outside of the buffer are skipped**, where Ratatui indexes the buffer (canvas layers and
  labels, chart axes). `HalfBlockGrid::paint` ignores dots outside of the grid instead of failing.
- **Area charts.** The `Area` graph type and `FilledLine`, which Ratatui 0.30 has although the roadmap
  did not list them, are ported with their tests.
- **Dates** are `src/date.lisp`: a `date` structure, leap years, month lengths, weekday (0 is Sunday),
  day numbers since 1970-01-01, Sunday-based week numbers and `date-today` from the Lisp clock. It
  replaces the `time` crate. A date styler is `nil`, a function of a date that returns a style
  designator, or a `calendar-event-store` (a hash table by day number); `date-style` is the generic
  function `DateStyler::get_style`. The show-surrounding, weekday header and month header options
  take a style designator, or `nil` to turn them off.
- **Tests.** All the tests of `canvas.rs` and `canvas/*` (the rstest cases of the horizontal, vertical
  and diagonal lines for every marker, the off-grid, straight, diagonal and filled line cases, the rectangle and circle
  buffers and the two map buffers, kept in `tests/data/map/`), `chart.rs` and `calendar.rs` are ported;
  the Rust tests that only check traits (`Debug`, `Clone`, `PartialEq`) are not. `time` and `strum`
  tests do not apply. The tests of `date.lisp` are new.
- **Timing.** `scripts/perf-graphics.lisp` renders charts, canvases and calendars many times and
  prints the times; it asserts nothing.

## Phase 10 decisions

Ratatui has `ratatui-macros` (`line!`, `span!`, `text!`, `constraints!`, `vertical!`, `horizontal!`, `row!`)
and leaves the application structure, error handling and the run loop to the user. Phase 10 is where
TUILISP stops following Ratatui and uses what Common Lisp has. Nothing here has a Ratatui test to port;
the behaviour is covered by new tests.

- **Two systems.** The pure parts are in the core `tuilisp`: `with-layout`, `compose-style` and its
  macros, `define-widget`, the application protocol and `define-app`, `key-case`, and the conditions.
  They are ANSI Common Lisp with no implementation-specific code, so they run on CCL and ECL in CI. The
  parts that need threads are in the new system `tuilisp-app` (`app/`, depends on `tuilisp`,
  `tuilisp-ansi` and `bordeaux-threads`): the loop, the message queue, the registry, inspection.
- **`with-layout`** is a macro over `layout` and `destructuring-bind`: `(with-layout (:vertical 3 (:fill 1)
  :in frame) (header body) ...)`. Constraints are an integer (a length), `(:kind args...)` with the
  arguments evaluated, a bare `:fill`, or any form giving a constraint designator; options are `:in`
  (required; a rect or a frame), `:margin`, `:horizontal-margin`, `:vertical-margin`, `:flex` and
  `:spacing`. Counts and options are checked when the macro expands, and the number of areas when it
  runs. `nil` or `_` ignores an area. The areas come from the same solver and cache as `split`, so they
  are those of Ratatui.
- **Style composition** is `compose-style`, a function of parts: styles, modifier keywords, `:not`
  modifier, `:fg`, `:bg`, `:on` (background), `:underline-color`, a color keyword (foreground) or an
  argument list of `style`. `with-styles` binds names like `let*`, so a style can build on an earlier
  one; `define-style` is `defparameter` (re-evaluating it changes the style, which is what a live
  application needs); `styled` makes a span. They build on `patch-style`, so the result is exactly what
  patching by hand gives.
- **`define-widget`** defines a class (superclass `widget`, or `(:include ...)`), a constructor
  `make-name` with the slots as keywords, accessors `name-slot`, a `print-object` that shows the slots,
  and `render` / `render-stateful` methods in which the slots are variables (`with-slots`) and `area`,
  `buffer` (and `state`) are the parameters. `(:block t)` adds a `block` slot that is drawn around the
  widget with the area narrowed to its inside, as the built-in widgets do. Widgets are CLOS objects
  where the built-in ones are structures: redefining a widget class updates the existing objects, which
  is what hot reloading needs, and `render` is a method, so a widget is also drawn by `render-widget` and
  by the other widgets. The names are interned in the home package of the name, or in the current package if the name is a symbol
  that the current package only inherits (a widget called `centered` must not define `make-centered` in
  `tuilisp`).
- **The application protocol** is five generic functions on the state (`app-init`, `app-update`, `app-view`,
  `app-minimum-size`, `app-subscriptions`) and `define-app`, which defines a state class and the methods
  that its options give. This is the CLOS equivalent of Elm's `init`/`update`/`view`/`subscriptions`:
  the state is mutated by `app-update` instead of returned, because the state object is what the REPL
  looks at and what a class redefinition updates in place. A message is an event or any object; `:quit`
  returned from `app-update` ends the application, which is the whole command language. There are no
  commands apart from that: timers come from `app-subscriptions` (a list of `(seconds message)`), and
  anything else can be sent from any thread with `app-send`.
- **`key-case`** matches key presses: keys are codes, lists of codes, or `(:control #\c)`; shift only
  counts if it is named, because a capital letter reaches the program with or without it depending on
  the terminal; releases never match.
- **Conditions.** `terminal-too-small` (restarts `use-minimum-size`, `wait-for-resize`), signalled by
  `require-minimum-size`; `widget-render-error` (`skip-widget`, `render-placeholder`, `retry`),
  signalled by `render-guarded`, which `render-widget` uses while `*render-guard*` is true. The guard is
  off by default, so a widget error in a program that does not ask for it is the same error as before; the
  application loop turns it on around the view. `render-guarded` signals from inside the handler of the
  original error, so the restarts run where the error happened and `retry` re-renders after a fix. An
  error in a widget inside another guarded widget belongs to the innermost. Both conditions derive from
  `tuilisp-error`; the `restore-terminal` restart of the loop leaves the application and restores the
  terminal (the generic function of the same name already existed, a restart has its own namespace).
- **The loop** (`tuilisp-app`): one turn takes the queued messages, starts due timers, draws if
  something changed or `:refresh` seconds passed, then waits at most `:poll` seconds for an event. The
  application lock is held while `app-update` runs and while a frame is drawn. The redraw every refresh
  interval (0.1 s) is what makes a redefinition appear without input; the diff keeps it free of output
  when nothing changed. `app-send` is a list under its own small lock, so it never waits for a frame.
  Messages from `app-send` wait at most one poll interval, since an event source cannot be woken from
  another thread portably.
- **Hot reload is not a feature of the loop.** It follows from the view, update and the others being
  generic functions that are called through their names on every frame, and from the state being a
  CLOS object. The loop only has to not capture anything: `:view` and `:update` accept symbols, which
  are called through the symbol each time. `define-widget`, `define-app` and `define-style` are
  written to be evaluated again; the tests of `tuilisp-app` redefine each of them in a running application.
- **Errors in the loop are data.** The loop catches errors in the view (a panel), in a widget (a box), in
  `app-update` (the message is dropped) and in the terminal (counted, 50 in a row end the loop), records
  them as `app-failure` objects with the condition inside and goes on; the terminal is restored when the loop
  ends in any way, as `with-ansi-terminal` always did. `:errors :debugger` stops catching them and
  leaves the loop's restarts to the debugger.
- **Examples.** `examples/counter-idiomatic.lisp` is 53 lines (39 without comments and blanks) against
  86 (61) for `counter-app.lisp` plus `counter.lisp`; `examples/data-widgets-idiomatic.lisp` is 112 (94)
  against 144 (119): the rest is the widgets' own arguments, which the macros do not shorten. The
  rewrite moves the layout, key handling, the application loop and the terminal into the library.
  Both are driven in the tests of `tuilisp-app` on the test backend.
- **Not done.** No commands with results (an HTTP call whose answer becomes a message): any thread can
  `app-send`, which is the same thing without a framework. No component tree or focus manager. No
  macro for `Block` and `Paragraph` construction: the `make-` functions already take keywords. No
  attempt to make `defstruct` hot-reloadable.
- **Verification.** The tests of the core macros and conditions are part of `scripts/run-tests.lisp`.
  The system `tuilisp-app` has its own, `scripts/run-app-tests.lisp`, because CCL and ECL in CI may
  lack threads or Bordeaux-Threads; it passes on SBCL on Windows and on Linux (WSL). The interactive loop
  was run in a Linux pseudo-terminal with `tools/pty/drive-app.py`; it was not run in Windows Terminal.
