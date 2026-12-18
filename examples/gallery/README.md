# Example gallery

Ten examples ported from the applications of Ratatui v0.30.2 (`examples/apps/` in its repository),
written with the idiomatic API of TUILISP: `define-app`, `with-layout`, `define-widget`, `key-case`
and the style macros (`with-styles`, `define-style`, `styled`). Each file starts with a comment that
says which example it ports and what is different, and each one is one self-contained file that you
can read next to the Rust original.

They need the system `tuilisp-app` (and so `tuilisp-ansi`, which opens the terminal). From the
repository, with Quicklisp installed, run one with:

```sh
sbcl --load ~/quicklisp/setup.lisp \
     --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
     --eval '(ql:quickload "tuilisp-app")' \
     --load examples/gallery/popup.lisp \
     --eval '(tuilisp-gallery-popup:main)' --eval '(quit)'
```

Change `popup` in the file name and in the package name for another example (the package of
`examples/gallery/NAME.lisp` is `tuilisp-gallery-NAME`, and `main` is exported from it). Loading the
file defines the application and does not start it; only `main` does. In a REPL with Swank or Slynk
you can also `(tuilisp-app:start-app 'tuilisp-gallery-popup:popup)` and redefine the view while it
runs, as [docs/repl-development.md](../../docs/repl-development.md) describes.

| Example | Ports | What it shows | Package and class | Keys |
|---|---|---|---|---|
| [popup.lisp](popup.lisp) | `popup` | A modal over content: the `clear` widget resets the cells under it, and `with-layout` with `:flex :center` finds the middle | `tuilisp-gallery-popup`, `popup` | `p` toggles the popup, `Escape` closes it, `q` quits |
| [gauges.lisp](gauges.lisp) | `gauge` | Four gauges (percent, ratio with a label, with and without partial blocks), a timer through `:subscriptions` | `tuilisp-gallery-gauges`, `gauges` | `Enter` or space starts, `r` resets, `q` quits |
| [table.lisp](table.lisp) | `table` | A table with four-line rows, row, column and cell selection, a column span, a scrollbar, four palettes from `tailwind` | `tuilisp-gallery-table`, `people-table` | arrows or `hjkl` move, `Shift`+left/right change the palette, `q` quits |
| [scrollbar.lisp](scrollbar.lisp) | `scrollbar` | Four scrollbars of other kinds around the same text: vertical and horizontal, with and without arrows, custom symbols | `tuilisp-gallery-scrollbar`, `scrollbars` | arrows or `hjkl` scroll, `q` quits |
| [chart.lisp](chart.lisp) | `chart` | An animated chart of two sines in a sliding window, a bar chart and a line chart, legends | `tuilisp-gallery-chart`, `charts` | space pauses, `q` quits |
| [canvas.lisp](canvas.lisp) | `canvas` | Four canvases: the world map, drawing with the mouse, a bouncing ball and rectangles; the markers cycle | `tuilisp-gallery-canvas`, `canvases` | `hjkl` move the label, `Enter` changes the marker, drag the mouse, `q` quits |
| [flex.lisp](flex.lisp) | `flex` | The constraint and flex explorer: examples of constraints laid out under each flex mode and spacing, with the widths they get | `tuilisp-gallery-flex`, `flex-explorer` | left/right flex mode, up/down scroll, `+` `-` spacing, `q` quits |
| [demo.lisp](demo.lisp) | `demo` | The classic three-tab tour: gauges, sparkline, list and bar chart; servers and a map; the table of colors | `tuilisp-gallery-demo`, `demo` | left/right or `Tab` switch tabs, up/down select, `t` toggles the enhanced graphics, `q` quits |
| [calendar.lisp](calendar.lisp) | `calendar-explorer` | The twelve months of a year with holidays, seasons, today and the selected day; six calendar styles | `tuilisp-gallery-calendar`, `calendar-explorer` | `hjkl` move, `n` `p` change the month, `s` changes the style, `q` quits |
| [inline.lisp](inline.lisp) | `inline` | An inline viewport of eight rows below the cursor with downloads in progress, finished ones printed above it with `insert-before` | `tuilisp-gallery-inline`, `downloads` | `q` quits (it also ends when every download is done) |

Terminals of 80 columns by 24 rows are enough for all of them except `calendar.lisp`, which wants 80 by 26
(the minimum size of each one is in its `define-app`). A smaller terminal shows the message of `:minimum-size` instead of
a broken screen.

## What was verified, and how

Every example is loaded in a test (`tests/gallery.lisp`, part of the tests of `tuilisp-app`) and has to
load without a warning. Each one is then started on the test backend, driven with key (and, for the
canvas, mouse) events and read back: the tests assert on the rendered text and on cells (the clear
widget really resets the background, the selected day of the calendar is the only white-on-red text,
the line gauge changes its symbol), on the state (selection, scroll positions, ticks) and that the
application quits when asked. Where an example has a timer, the test stops it or counts the ticks
itself, so that the results do not depend on the clock. The widths of the flex explorer are the ones
of the Ratatui layout solver.

**What was not verified:** the behaviour on a live terminal. Nobody has looked at these examples in
Windows Terminal, in a Linux terminal emulator or in a pseudo-terminal: the colors, the braille and
block characters, the mouse in the canvas example, the resizing and the inline viewport (the cursor
position it starts from, the scroll of the lines printed above it) were checked only as cells of the
test backend. They were compiled and run on SBCL (Windows) only; CCL and ECL were not run. The
`tools/pty/` checks were not extended to the gallery.

## What the ports left out

`scatter` of the chart example (three tables of numbers), the second chart tab and the off-screen
buffer of the flex explorer's scrolling, the scrollbar of the flex explorer, the random signals of
`demo` (replaced by functions of a tick counter, so a screen can be reproduced) and the fake data of
`table` (a list of twenty names) are not ported. Each file says so in its header.
