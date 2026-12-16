# From Ratatui to TUILISP

TUILISP rebuilds [Ratatui](https://ratatui.rs) v0.30.2 in Common Lisp. The observable behaviour is
Ratatui's: the same inputs give the same buffers, and the tests of this repository are the tests of
Ratatui ported case by case (all 679 cases of the layout solver among them). The API is not a
transliteration: it is written the way Lisp programs are. This page is for someone who knows
Ratatui and wants the equivalent here. The reasoning behind each decision is in
[ratatui-notes.md](ratatui-notes.md); every exported name is in [reference.md](reference.md).

The Lisp snippets below were evaluated for this page on SBCL; the Rust snippets are Ratatui code
written for the comparison. Where a snippet is a real test or example of this repository, the file is
named.

Contents: [the rules of the translation](#the-rules-of-the-translation) · [types and functions](#types-and-functions) ·
[widgets and the render protocol](#widgets-and-the-render-protocol) · [side by side](#side-by-side) ·
[idiom differences](#idiom-differences) · [what is not ported](#what-is-not-ported-and-why) ·
[what Lisp adds](#what-lisp-adds)

## The rules of the translation

| Ratatui | TUILISP |
|---|---|
| `Type::new(...)` | a function with the type's name (`(rect 1 2 3 4)`, `(pos 1 2)`, `(span "x")`) or `make-type` (`make-table`, `make-gauge`) |
| `Type::default()` | `make-type` with no arguments, or a function such as `(layout-default)` |
| Builder method `.foo(x)` on a widget | a keyword argument `:foo x` of the constructor, or `(type-with widget :foo x)` to get a changed copy |
| A getter | an accessor `type-foo` |
| `Enum::Variant` | a keyword: `:left`, `:top-to-bottom`, `:scatter`, with the type `(member ...)` |
| `Option<T>` | `nil` for `None` |
| `Vec`, arrays, iterators | lists and vectors; iterators are lists (`rect-rows`, `rect-columns`) |
| Operators (`Rect + Offset`) | named functions (`rect-offset`) |
| `Display` / `FromStr` | `type-string` / `parse-type` (`color-string`, `parse-color`) |
| Names that clash with Common Lisp | `Position` is `pos`, `Block` is `block-widget` (built with `make-block`), `List` is `list-widget`, `Fill`, `Clear` and `Shadow` are `fill-widget`, `clear-widget`, `shadow-widget`, canvas `Line` is `canvas-line`, `Map` is `world-map` |

## Types and functions

Geometry and layout:

| Ratatui | TUILISP |
|---|---|
| `Rect::new(x, y, w, h)` | `(rect x y w h)` |
| `rect.inner(Margin::new(h, v))` | `(rect-inner rect (margin h v))` |
| `rect.intersection(other)`, `union`, `contains(pos)` | `rect-intersection`, `rect-union`, `rect-contains-p` |
| `rect + offset`, `rect - offset` | `rect-offset`, `rect-subtract-offset` |
| `rect.rows()`, `columns()`, `positions()` | `rect-rows`, `rect-columns`, `rect-positions` (lists), `do-rect-positions` |
| `Position`, `Size`, `Margin`, `Offset` | `pos`, `size`, `margin`, `offset` |
| `Layout::vertical([...])` / `horizontal` | `(layout-vertical constraints)` / `(layout-horizontal constraints)`; `(layout direction constraints &key margin flex spacing)` |
| `layout.split(area)` | `(split layout area)`: a list of rects |
| `let [a, b] = layout.areas(area)` | `(destructuring-bind (a b) (layout-areas layout area) ...)` or the macro `with-layout` |
| `layout.spacers(area)` | `layout-spacers` |
| `.margin(n)`, `.flex(f)`, `.spacing(n)` | keyword arguments of `layout`, or `layout-with` |
| `Constraint::Length(n)` | `n` or `(:length n)` |
| `Constraint::Min(n)`, `Max`, `Percentage`, `Ratio(a, b)`, `Fill(n)` | `(:min n)`, `(:max n)`, `(:percentage n)`, `(:ratio a b)`, `(:fill n)`: plain lists |
| `Constraint::from_lengths(...)` | `constraints-from-lengths` and the like |
| `Flex::SpaceBetween` | `:space-between` (`:legacy :start :end :center :space-between :space-evenly :space-around`) |
| `Alignment::Center`, `Direction::Vertical` | `:center`, `:vertical` |
| `Layout::init_cache(n)` | `(setf (layout-cache-size) n)`, `clear-layout-cache` |

Style and text:

| Ratatui | TUILISP |
|---|---|
| `Style::new().fg(Color::Red).bold()` | `(style :fg :red :add-modifier :bold)` or `(compose-style :red :bold)` |
| `Color::Red`, `Color::DarkGray` | `:red`, `:dark-gray` |
| `Color::Rgb(r, g, b)`, `Color::Indexed(i)` | `(rgb r g b)`, `(indexed i)` |
| `Modifier::BOLD \| Modifier::ITALIC` | `(modifier :bold :italic)`, an integer bit mask with Ratatui's bits |
| `style.patch(other)` | `patch-style` |
| `Stylize`: `"x".red().bold()` | `(bold (red "x"))`: the styled object comes first; works on strings, spans, lines, text, widgets (the generic functions `style-of` and `restyle`) |
| `Span::raw`, `Span::styled(s, style)` | `(span s)`, `(span s style)` |
| `Line::from(vec![...])` | `(line (list span...))` (also a string, or a line to restyle) |
| `Text::from(...)` | `(ensure-text designator)`; a string with newlines is a text with several lines |
| `Masked` | `masked` |
| `symbols::line::Set`, `border::Set`, `bar`, `block`, `shade` | `line-set` and `+line-normal+`, `border-set` and `+border-plain+`, `+bar-nine-levels+`, `+shade-light+` ... |
| `Marker::Braille`, `Marker::HalfBlock` | `:braille`, `:half-block`; custom: `(:custom char)` |
| `tailwind::SLATE.c500` | `(tailwind :slate 500)` |
| Unicode width (`unicode-width`) | `string-width` and tables generated from the same Unicode data (`src/unicode.lisp`) |

Buffer, terminal and events:

| Ratatui | TUILISP |
|---|---|
| `Buffer::empty(area)` | `(buffer area)` |
| `buf[(x, y)]`, `buf.set_string(x, y, s, style)` | `(buffer-ref buffer x y)`, `(buffer-set-string buffer x y s style)` |
| `Buffer::with_lines([...])` | `(buffer-from-lines lines)` |
| `buffer.diff(&other)` | `(buffer-diff old new)` |
| `Cell` | `cell` with `cell-symbol`, `cell-fg`, ... |
| `Terminal::new(backend)` | `(make-terminal backend &key viewport)`; the macro `with-terminal` leaves it afterwards |
| `terminal.draw(\|frame\| ...)` | `(draw terminal (lambda (frame) ...))` |
| `Viewport::Inline(n)`, `Fixed(rect)` | `:viewport '(:inline n)`, `'(:fixed rect)`; the default is `:fullscreen` |
| `Frame::area()`, `buffer_mut()` | `frame-area`, `frame-buffer` |
| `frame.render_widget(w, area)` | `(render-widget frame w area)` |
| `frame.render_stateful_widget(w, area, &mut state)` | `(render-stateful-widget frame w area state)` |
| `frame.set_cursor_position(pos)` | `(set-cursor-position frame x y)` |
| `terminal.insert_before` | `insert-before` |
| `TestBackend::new(w, h)`, `assert_buffer_eq!` | `(make-test-backend w h)`, `test-backend-assert-buffer`, `test-backend-assert-lines` |
| `CrosstermBackend` and raw mode | the system `tuilisp-ansi`: `with-ansi-terminal` (Unix and Windows) |
| `crossterm::event::read()` / `poll(timeout)` | `(read-event source)` / `(poll-event source timeout)` |
| `Event::Key(KeyEvent { code, modifiers, kind })` | `key-event` with `key-event-code`, `key-event-modifiers`, `key-event-kind`; `mouse-event`, `resize-event`, `paste-event`, `focus-event` |
| `KeyCode::Char('q')`, `KeyCode::Up` | `#\q`, `:up` |
| `KeyModifiers::CONTROL` | `:control` (a bit mask in `key-event-modifiers`; `has-key-modifier-p`) |

## Widgets and the render protocol

| Ratatui | TUILISP |
|---|---|
| `trait Widget { fn render(self, area, buf) }` | the generic function `(render widget area buffer)` |
| `trait StatefulWidget` | `(render-stateful widget area buffer state)` |
| `WidgetRef`, `StatefulWidgetRef` | not needed: widgets are values that `render` does not consume |
| `Block::bordered().title("t")` | `(bordered-block :titles '("t"))`; `(make-block ...)` for the general case; `block-with` copies |
| `Borders::TOP \| Borders::BOTTOM` | `(logior +borders-top+ +borders-bottom+)` or the keywords `'(:top :bottom)`; `BorderType::Rounded` is `:rounded` |
| `Paragraph::new(t).block(b).wrap(Wrap { trim: true })` | `(paragraph t :block b :wrap :trim)`; `paragraph-with` copies |
| `List::new(items)`, `ListItem`, `ListState` | `(make-list-widget items ...)`, `make-list-item`, `(make-list-state :selected 0)`; `list-state-select`, `list-state-select-next` ... |
| `Table::new(rows, widths)`, `Row`, `Cell`, `TableState` | `(make-table rows widths ...)`, `make-table-row`, `make-table-cell`, `make-table-state` |
| `Tabs`, `Scrollbar` + `ScrollbarState`, `Gauge`, `LineGauge`, `Sparkline` | `make-tabs`, `make-scrollbar` + `make-scrollbar-state`, `make-gauge`, `make-line-gauge`, `make-sparkline` |
| `BarChart`, `Bar`, `BarGroup` | `make-bar-chart`, `make-bar`, `make-bar-group` |
| `Canvas`, `Line`, `Rectangle`, `Circle`, `Points`, `Map` | `make-canvas`, `make-canvas-line`, `make-rectangle`, `make-circle`, `make-points`, `make-world-map`; a function of the painter is also a shape |
| `Chart`, `Axis`, `Dataset` | `make-chart`, `make-axis`, `make-dataset` |
| `Monthly`, `CalendarEventStore` | `make-monthly`, `make-calendar-event-store` (and `date`, a small replacement of the `time` crate) |
| `Clear`, `Shadow` | `make-clear`, the `shadow-*` constructors |

## Side by side

**Geometry.** Rust on the left in each pair, Lisp on the right.

```rust
let r = Rect::new(0, 0, 10, 5);
let inner = r.inner(Margin::new(1, 1));        // 8x3 at (1, 1)
let both = r.intersection(Rect::new(3, 3, 5, 5));
```

```lisp
(let ((r (rect 0 0 10 5)))
  (rect-inner r (margin 1 1))                  ; => #<RECT 8x3+1+1>
  (rect-intersection r (rect 3 3 5 5)))        ; => #<RECT 2x2+3+3>
```

**Layout.** The same split three ways: the solver call, the `areas` destructuring and the macro
(the cases of `tests/layout.lisp` call `split` as in the first):

```rust
let layout = Layout::vertical([Constraint::Length(3), Constraint::Fill(1)]);
let [header, body] = layout.areas(area);
```

```lisp
(split (layout-vertical (list 3 '(:fill 1))) (rect 0 0 10 10))
;; => (#<RECT 10x3+0+0> #<RECT 10x7+0+3>)

(with-layout (:vertical 3 (:fill 1) :in (rect 0 0 10 10)) (header body)
  (list header body))
;; => (#<RECT 10x3+0+0> #<RECT 10x7+0+3>)
```

`with-layout` uses the same solver and cache, so the rectangles are Ratatui's. It also takes
`:margin`, `:flex` and `:spacing`, and `_` for an area you do not need.

**Style.** Builders become keywords or a composition function; Stylize works on anything:

```rust
let style = Style::new().fg(Color::Red).add_modifier(Modifier::BOLD);
let span = "x".red().bold();
```

```lisp
(style :fg :red :add-modifier :bold)           ; => #<STYLE :FG :RED :ADD-MODIFIER :BOLD>
(compose-style :red :bold)                     ; the same style (EQUALP)
(bold (red "x"))                               ; => #<SPAN "x" (STYLE :FG :RED :ADD-MODIFIER :BOLD)>
```

**Widgets are values, and `-with` copies them.** Ratatui's consuming builder methods have no
equivalent because the widgets are immutable; `tests/paragraph.lisp` renders each case with a plain,
a wrapped and a trimmed paragraph made this way:

```rust
let p = Paragraph::new(text).block(Block::bordered().title("t")).wrap(Wrap { trim: true });
```

```lisp
(let* ((p (paragraph "x" :block (bordered-block :titles '("t"))))
       (trimmed (paragraph-with p :wrap :trim)))   ; p itself is unchanged
  trimmed)
```

**A stateful widget.** The state is a mutable structure that you keep between frames
(`examples/data-widgets-idiomatic.lisp` does this with a list, a table and a scrollbar):

```rust
let mut state = ListState::default().with_selected(Some(1));
frame.render_stateful_widget(list, area, &mut state);
state.select_next();
```

```lisp
(let ((state (make-list-state :selected 1)))
  (render-stateful-widget frame (make-list-widget '("a" "b")) area state)
  (list-state-select-next state))
```

**Drawing and reading the screen.** `tests/terminal.lisp` is full of this shape; the test backend
keeps the screen as lines:

```rust
let mut terminal = Terminal::new(TestBackend::new(3, 1))?;
terminal.draw(|f| f.render_widget("hey", f.area()))?;
terminal.backend().assert_buffer_lines(["hey"]);
```

```lisp
(let ((backend (make-test-backend 3 1)))
  (with-terminal (terminal backend)
    (draw terminal (lambda (frame) (render-widget frame "hey" (frame-area frame)))))
  (test-backend-lines backend))                ; => ("hey")
```

**The event loop.** In Rust you write the loop. The counter of `examples/counter-app.lisp` is that loop
in Lisp, and `examples/counter-idiomatic.lisp` is the same program with the application protocol, which
has no Ratatui counterpart:

```rust
loop {
    terminal.draw(|f| render(f, &app))?;
    if let Event::Key(key) = event::read()? {
        if key.code == KeyCode::Char('q') { break; }
    }
}
```

```lisp
(loop until (app-quit app)
      do (draw terminal (lambda (frame) (render-app frame app)))
         (handle-event app (read-event events)))
```

```lisp
(define-app counter ((count 0))                ; examples/counter-idiomatic.lisp
  (:update (state message)
    (key-case message (#\q :quit) ((:up #\+ #\=) (incf count))))
  (:view (state frame) ...))
```

## Idiom differences

- **Immutable widgets, mutable states.** Widgets and the values of geometry, style and text are
  structures with read-only slots: an operation returns a new value, and you compare with `equalp`.
  The states (`list-state`, `table-state`, `scrollbar-state`) are mutable and have `setf`-able
  accessors, like Ratatui's `&mut` states.
- **The widget protocol is a generic function.** `render` is a generic function with methods for
  strings, `span`, `line`, `text` and every widget, so a string is a widget and your own class is one
  when it defines a method (`define-widget` writes the class, the constructor and the method). This is
  why `WidgetRef` has no equivalent: Ratatui needs a second trait to render a widget by reference.
- **Keyword arguments instead of builders.** `(make-gauge :percent 65 :block b :use-unicode t)` is
  `Gauge::default().percent(65).block(b).use_unicode(true)`. The designators are lenient: a style
  argument takes a style, a color keyword or a modifier keyword; a text argument takes a string, a span,
  a line or a text (`ensure-style`, `ensure-text`, `ensure-line`, ...), which plays the part of Rust's
  `Into<...>` conversions.
- **Enums and flags are keywords and integers.** Border types, alignments, flex modes, markers,
  graph types, wrap modes and so on are keywords, checked by `check-type` or `ecase`. Bit flags
  (borders, modifiers, key modifiers) are integers with Ratatui's bits.
- **Errors are conditions with restarts.** Where Ratatui returns `Result` or panics, TUILISP signals a
  condition: `buffer-index-error`, `color-parse-error`, the solver errors under `solver-error`,
  `terminal-too-small` (restarts `use-minimum-size` and `wait-for-resize`) and `widget-render-error`
  (restarts `skip-widget`, `render-placeholder` and `retry`). Some places that panic in Ratatui skip
  the cell instead (a scrollbar or a chart drawn outside of the buffer).
- **Macros for the repetitive parts.** `with-layout`, `compose-style`, `with-styles`, `define-style`,
  `define-widget`, `define-app` and `key-case` correspond in spirit to `ratatui-macros`, and go
  further: see [repl-development.md](repl-development.md).
- **Redefinition.** `define-widget`, `define-app` and `define-style` are written to be evaluated again,
  and the application protocol is a set of generic functions called on every frame, so a running
  application picks up a new definition on its next frame. Ratatui programs are recompiled.
- **Numbers.** Coordinates and sizes are `u16` values with Ratatui's saturating arithmetic; rounding
  follows Rust (`f64::round` is half away from zero); gauges keep their ratio as a `double-float`.
- **Printing.** `princ` of a geometry value gives Ratatui's `Display` text (`3x4+1+2`); `prin1` gives
  `#<RECT 3x4+1+2>`. `style-form` and `span-form` give a form that rebuilds the value.

## What is not ported, and why

| Not ported | Why |
|---|---|
| `ratatui-crossterm`, `termion`, `termwiz`, `termina` backends | replaced by one backend, `tuilisp-ansi` (Unix and Windows), and `tuilisp-mezzano` for the Mezzano window system |
| `WidgetRef`, `StatefulWidgetRef` | generic functions make them unnecessary |
| `logo.rs`, `mascot.rs` | Ratatui branding |
| HSL and HSLuv conversions, `palette` and `anstyle` interoperation, serde | optional Rust integrations |
| Deprecated items (`Constraint::apply`, `LineGauge::gauge_style`, `Table::highlight_style`) | deprecated in Ratatui before 0.30 |
| The width_cjk variants | the library has no CJK-width mode |
| Tests of Rust traits (`Debug`, `Clone`, `PartialEq`, `From`) | no counterpart in Lisp |
| Examples about the Rust ecosystem (`async-github`, `tracing`) | no counterpart |

The `Layout` solver is a port of `kasuari`, not a binding: the same tableau and arithmetic, so that
the results are identical. The Unicode tables are generated from the Unicode data and not taken from
the Lisp implementation, which keeps the core portable.

## What Lisp adds

Nothing here is in Ratatui: the application protocol (`define-app`, with `app-init`, `app-update`,
`app-view`, `app-subscriptions`), running an application in its own thread with the REPL free
(`tuilisp-app`), hot reloading, inspection of a running application (`inspect-app`), error recovery
as restarts, and `define-widget`. [tutorial.md](tutorial.md) builds a program with them, and
[repl-development.md](repl-development.md) describes the workflow.
