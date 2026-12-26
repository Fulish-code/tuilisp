# Performance of the rendering pipeline

This page says how fast a frame is, where the time went, what was changed to make it faster and
what was tried and dropped. The target of phase 11 is 60 frames per second on a 200x60 terminal,
which leaves 16.7 ms per frame. Every scenario below is far inside that budget.

**The numbers are from SBCL on one machine.** CCL was benchmarked once with the same script (see
[Other implementations](#other-implementations)); ECL was not benchmarked. Do not read the numbers as
a promise: run the scripts on your own machine.

Contents: [what is measured](#what-is-measured) · [results](#results) · [where the time went](#where-the-time-went) ·
[what changed](#what-changed) · [tried and dropped](#tried-and-dropped) · [what limits remain](#what-limits-remain) ·
[sustained updates](#sustained-updates) · [rerunning](#rerunning)

## What is measured

`scripts/bench-pipeline.lisp` times these scenarios at 80x24 and 200x60. A frame draws through a
`terminal` and its `draw`, so it includes filling the buffer, the diff, the backend and the buffer swap.

| Scenario | What it does |
|---|---|
| fill only | Writes a screen full of styled text into a buffer: no terminal, no diff. Subtract it from a frame to get the cost of the pipeline itself. |
| frame, full redraw | Every frame is drawn after `clear`, so the whole screen is sent each time. Test backend. |
| frame, sparse update | The same screen every frame except a clock, a counter and a moving mark (about 15 cells): the common case of an application. Test backend or ANSI writer. |
| frame, heavy update | Every cell changes in every frame, in text and in style. Test backend or ANSI writer. |
| `buffer-diff` | The diff of two prepared buffers: 8 cells differ (sparse) or nearly all (heavy). |
| ANSI writer | `backend-draw` of the ANSI backend on a prepared diff, into a string stream. |
| widgets | A list (100 items), a table (60 rows) and a chart (100 points) rendered into one buffer. |

Each scenario runs in 7 rounds of about a quarter of a second, and the table shows the median round.
The script asserts nothing. "ANSI writer" scenarios write to a string stream, **not to a console**: the
speed of the console itself is not measured (see [what limits remain](#what-limits-remain)). The bytes
consed are per frame as `sb-ext:get-bytes-consed` reports them (the script asks for them only on SBCL);
they include what the benchmark itself conses (the strings it builds to fill the buffer, and the output
string of the ANSI scenarios), so they say how much the library conses only as differences.

Machine: AMD Ryzen 7 5700X (8 cores, 16 threads), Windows 11 Pro 10.0.26300, SBCL 2.6.10. A second
test run (CCL and ECL suites in WSL) was using the machine during part of the work, so each
column below is the median of three complete runs of the script, and the runs of one version
agreed within a few percent.

## Results

"Before" is the commit before the performance work (`823afe3`), "after" the head of this branch.
Milliseconds per frame (ms), frames per second (fps) and kilobytes consed per frame (KB).

| Scenario | Size | Before ms | Before fps | Before KB | After ms | After fps | After KB | Faster |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| fill only | 80x24 | 0.171 | 5,848 | 102 | 0.029 | 34,483 | 12 | 5.9x |
| frame, full redraw (test backend) | 80x24 | 0.444 | 2,252 | 342 | 0.148 | 6,757 | 252 | 3.0x |
| frame, sparse update (test backend) | 80x24 | 0.292 | 3,425 | 104 | 0.053 | 18,868 | 13 | 5.5x |
| frame, heavy update (test backend) | 80x24 | 0.367 | 2,725 | 342 | 0.135 | 7,407 | 252 | 2.7x |
| frame, sparse update (ANSI writer) | 80x24 | 0.293 | 3,413 | 107 | 0.054 | 18,519 | 13 | 5.4x |
| frame, heavy update (ANSI writer) | 80x24 | 0.579 | 1,727 | 486 | 0.143 | 6,993 | 176 | 4.0x |
| `buffer-diff`, sparse | 80x24 | 0.083 | 12,048 | 0.5 | 0.017 | 58,824 | 0.5 | 4.9x |
| `buffer-diff`, heavy | 80x24 | 0.093 | 10,753 | 120 | 0.045 | 22,222 | 120 | 2.1x |
| ANSI writer, sparse | 80x24 | 0.009 | 111,111 | 8.8 | 0.001 | (over 500,000) | 1.5 | 9x |
| ANSI writer, heavy | 80x24 | 0.273 | 3,663 | 263 | 0.061 | 16,393 | 43 | 4.5x |
| widgets: list, table, chart | 80x24 | 0.505 | 1,980 | 300 | 0.273 | 3,663 | 300 | 1.8x |
| fill only | 200x60 | 1.060 | 943 | 637 | 0.181 | 5,525 | 75 | 5.9x |
| frame, full redraw (test backend) | 200x60 | 2.836 | 353 | 2,137 | 0.962 | 1,040 | 1,575 | 2.9x |
| frame, sparse update (test backend) | 200x60 | 1.853 | 540 | 639 | 0.325 | 3,077 | 76 | 5.7x |
| frame, heavy update (test backend) | 200x60 | 2.422 | 413 | 2,137 | 0.896 | 1,116 | 1,575 | 2.7x |
| frame, sparse update (ANSI writer) | 200x60 | 1.853 | 540 | 642 | 0.325 | 3,077 | 76 | 5.7x |
| frame, heavy update (ANSI writer) | 200x60 | 3.658 | 273 | 3,055 | 0.880 | 1,136 | 1,125 | 4.2x |
| `buffer-diff`, sparse | 200x60 | 0.521 | 1,919 | 0.5 | 0.108 | 9,259 | 0.5 | 4.8x |
| `buffer-diff`, heavy | 200x60 | 0.590 | 1,695 | 750 | 0.298 | 3,356 | 750 | 2.0x |
| ANSI writer, sparse | 200x60 | 0.007 | 142,857 | 8.2 | 0.001 | (over 500,000) | 1.6 | 7x |
| ANSI writer, heavy | 200x60 | 1.683 | 594 | 1,668 | 0.357 | 2,801 | 280 | 4.7x |
| widgets: list, table, chart | 200x60 | 2.376 | 421 | 828 | 0.874 | 1,144 | 828 | 2.7x |

How to read it:

- A 200x60 frame where every cell changes, written as ANSI, took 3.7 ms and takes 0.9 ms: 4 times the
  frames per second, 1,136 against a target of 60. The common sparse frame takes 0.33 ms (3,077 fps).
- The sparse ANSI writer rows are at the resolution of the timer: they say "much less than a hundredth
  of a millisecond", not that the writer costs exactly 0.001 ms.
- A heavy `buffer-diff` still conses 750 KB at 200x60 (12,000 changes at 64 bytes each). That is the
  result itself: `buffer-diff` returns a list of `(x y cell)` lists, and the backend protocol takes that
  list (see [what limits remain](#what-limits-remain)). The sparse diff conses nothing but its result.
- The widgets row did not change in bytes: only the time went down, through cheaper style and index
  work in the buffer. What the widgets themselves allocate (layout, lines, spans, chart points) was not
  touched.

## Where the time went

The profiles come from `scripts/profile-pipeline.lisp` (sb-sprof, 200x60), run on SBCL 2.6.0 under
WSL because the profiler is not available on SBCL for Windows. The percentages are of the samples taken
in a three second run of each scenario; there are only a few hundred samples per run, so read them as
orders of magnitude.

**Before** (CPU mode, "self" time):

| Scenario | Top entries |
|---|---|
| `buffer-diff`, sparse | `cell=` 26%, `buffer-diff` 25%, `string=*` 12% (inside `cell=`), `cell-symbol` 11%, `cell-width` 8%, `equalp` 5% |
| sparse frame, ANSI | `color-p` 10% (16% with its callee), `buffer-diff` 7%, `cell=` 6%, `buffer-ref` 6%, `buffer-index-or-nil` 5%, `buffer-set-stringn` 5% self and 55% with callees, `find-if` 4% |
| heavy frame, ANSI | `backend-draw` 5% self and 44% with callees, `reduce` 5% and `assoc` 4% (both from calling `modifier` for every flag of every cell), `color-p` 5%, `buffer-ref` 3%, `string-cell-width` 3% |

The allocation mode of sb-sprof names no callers here (it blames the allocation routines of the
runtime), so the allocation was found from the bytes consed per scenario in the benchmark instead:
the ANSI writer consed 1.7 MB for a frame of 12,000 cells (lists of SGR numbers, `&rest` lists, a list of
digits for every number) and the buffer fill 650 KB, of which 75 KB are the benchmark's own (a list and a fresh string for each
grapheme of each string drawn).

**After** the work below, the profile is flat: the diff is `buffer-diff` and `cell=` themselves, the
ANSI writer is `backend-draw` and the number writer, and the frame is `buffer-set-ascii` (now `buffer-set-narrow`), `cell-reset`
and `cell-set-style`. In the frame scenarios no entry is above 18% of the samples, and the diff alone is `buffer-diff`
(48%) and `cell=` (38%): nothing is left that is not the work itself.

## What changed

Every change is in portable ANSI Common Lisp. There is no implementation-specific code in `src/`, the
global optimization policy is untouched, and `safety` stays at its default except in two functions
(below). The tests of `tests/performance.lisp` keep the plain versions of the code that was replaced,
and check on random buffers that the new code gives exactly the same results.

1. **`buffer-diff`** (`src/diff.lisp`, `src/cell.lisp`). `cell=` no longer goes through `equalp` and
   `string=` with their generic dispatch: colors are compared by `color=` (`eq`, or the fields of an
   `rgb` or `indexed`), symbols by `symbols=` (`eq` first, then a loop on `simple-char-string`s, which
   the library already uses for its strings), and the diff options by `eq` before `equal`. The loop of
   `buffer-diff` has declared types and a first branch for the common case, a cell with no diff option.
   `cell-width` and the width test for one-character ASCII symbols are inline. Sparse diff: 4.8x faster;
   heavy: 2x.
2. **The ANSI writer** (`src/ansi.lisp`). `backend-draw` collects its output in a string that the
   backend keeps between calls and writes to the stream in pieces of up to 4,096 characters, instead of
   one `write-char` per character. SGR sequences are written parameter by parameter as they are found,
   with no lists of numbers, no `&rest` lists and no `append`; numbers are written digit by digit
   into the string; cursor positions are plain variables and not conses; and the masks of the
   modifiers are computed once at load time (`modifier` was being called for every flag of every
   cell). A symbol longer than the buffer goes straight to the stream. The output is byte for byte
   the same. Heavy writer: 4.7x faster, 6x less consing.
3. **Writing strings** (`src/buffer.lisp`). A string of printable ASCII, which is most of what a
   screen shows, is drawn without splitting it into graphemes: each character is one cell, with a
   symbol taken from a table of 95 shared one-character strings. That removes the list and the string
   of every cell, and makes the diff find equal symbols by `eq`. Nothing in the library changes the
   string of a cell in place, and a program that does must now copy it first. Other strings take the
   grapheme path as before.
4. **Cheaper stores in cells** (`src/cell.lisp`). `cell-reset` and `cell-set-style` store colors that
   are known to be valid (a constant, or the field of a style), so they skip the check of the slot
   type, which is a call of `color-p` for every store. They are the two functions that use
   `(optimize (safety 0))`, only around those stores, and they check their `cell` argument first.
5. **Buffer indices** (`src/buffer.lisp`). `buffer-index-or-nil` computes with declared types when the
   coordinates are fixnums (the general code stays for other integers), and `buffer-set-style`
   computes the index once per row instead of once per cell. Together with change 4 this is why
   the widgets scenario went from 2.4 ms to 0.9 ms.

## Tried and dropped

- **A faster `color-p`** (the common color first, then the named colors as a row of `eq` with the
  list written into the code). It looked worth it in the profile, where `color-p` was a quarter of the
  sparse frame, and it did make the buffer fill about 10% faster, but the frame scenarios measured
  slower on three repeated runs (a sparse test-backend frame 0.70 ms before and 0.82 to 0.85 ms
  after). I could not explain it, so it was dropped; avoiding the call (change 4) was the change that
  worked.
- **Widening the slot type of the cell colors to `(or keyword rgb indexed)`**, which would avoid the
  call too. Not done: it would stop `(setf (cell-fg cell) :not-a-color)` from being caught.
- **Comparing whole rows or regions before comparing cells.** Not tried, on reasoning and not on a
  measurement: cells are separate objects, so comparing a row costs what comparing its cells costs,
  and the rules for wide characters, the skip flags and forced widths work cell by cell. With the
  changes above an unchanged cell costs a few comparisons.
- **A global `(optimize (speed 3))`**, or `safety 0` in the diff. Not used: it would change the
  behavior of every error check of the library for a gain the local changes already got.
- **A faster test backend.** `backend-draw` of the test backend copies each cell it receives
  (`copy-cell`), which is where a full-redraw frame conses 1.5 MB. Left alone: the copy is what lets the
  tests keep the screen after the buffers are reset, and the test backend is not what an application
  uses.

## What limits remain

- **The console.** The ANSI scenarios write to a string. A frame where every cell changes is 43,000
  characters at 200x60, so 60 fps is 2.6 MB per second of escape sequences. How fast the console
  takes them is a matter of the terminal: Windows Terminal handles it, the old console host is slower,
  and a remote shell is limited by the network. Only the sparse frame (about 250 characters) is cheap
  anywhere. This was not measured.
- **The result of `buffer-diff` is a list of `(x y cell)` lists**, and `backend-draw` takes one. That is
  the protocol of the backends since phase 1 and part of the API, so it stays. It costs 64 bytes per
  changed cell, the main remaining allocation of a heavy frame.
- **The widgets** allocate what they need (layout, lines, spans, chart points): the widgets scenario
  conses 828 KB at 200x60 and only its time was reduced.
- **Whole-buffer work per frame**: resetting the previous buffer after each frame touches every cell
  (about a tenth of the time of a sparse frame at 200x60).
- **The sprof profile is of SBCL only**, and the benchmark has only been run on SBCL (and once
  on CCL), so all of this says nothing about ECL or Mezzano.

## Sustained updates

`scripts/soak-pipeline.lisp` (SBCL only) draws 12,000 frames of random changes through a terminal
on the ANSI backend and on the test backend, at both sizes, and compares the heap after a full garbage
collection after a warm-up of 500 frames and after every batch of 1,500 frames. It exits with status 1
if the retained heap grows by more than 256 KB. On the machine above the growth was between 0 and
95 KB over the 12,000 frames in the four runs, without a trend from one batch to the next, and the
frame time stayed at 0.07 ms (median) at 80x24 and 0.33 ms at 200x60. The 99th percentile of a frame
was 0.2 to 1.5 ms, and the slowest frame of any run 4.1 ms, so garbage collection never took a frame
near the 16.7 ms budget.

## Other implementations

The test suite, including the new equivalence tests, passes on CCL 1.14 and on ECL 24.5 (run in WSL on
the tree of this branch; the test `the-checker-finds-a-missing-docstring` of the baseline does not even compile on CCL
and ECL, because of a `return-from` inside the `test` macro, so I ran them on a copy with that
line taken out; that test is not part of this work). CCL numbers: see the table below (200x60 only), which is one run of
the same script under WSL, with a Linux CCL 1.14, on a machine that was also running other work, so use it for the shape and not the figures. The gain is smaller than on SBCL but it is there in every scenario; frames take longer on CCL, and the slowest one, 4.0 ms (a full redraw on the test backend), is still far from 16.7 ms.

| Scenario | Size | Before ms | After ms | Faster |
|---|---|---:|---:|---:|
| fill only (no terminal) | 200x60 | 1.729 | 0.693 | 2.5x |
| frame, full redraw (test backend) | 200x60 | 5.324 | 4.038 | 1.3x |
| frame, sparse update (test backend) | 200x60 | 2.686 | 1.456 | 1.8x |
| frame, heavy update (test backend) | 200x60 | 4.869 | 3.247 | 1.5x |
| frame, sparse update (ANSI writer) | 200x60 | 2.725 | 1.420 | 1.9x |
| frame, heavy update (ANSI writer) | 200x60 | 6.950 | 2.872 | 2.4x |
| buffer-diff, sparse | 200x60 | 0.604 | 0.287 | 2.1x |
| buffer-diff, heavy | 200x60 | 1.124 | 0.885 | 1.3x |
| ANSI writer, sparse | 200x60 | 0.017 | 0.005 | 3.4x |
| ANSI writer, heavy | 200x60 | 3.086 | 1.016 | 3.0x |
| widgets: list + table + chart | 200x60 | 3.476 | 2.423 | 1.4x |

## Rerunning

```sh
# the benchmark: prints the table; any implementation (the bytes consed column needs SBCL)
sbcl --non-interactive --load scripts/bench-pipeline.lisp
ccl --batch --load scripts/bench-pipeline.lisp
ecl --load scripts/bench-pipeline.lisp

# the profile: SBCL on Linux (or WSL); sb-sprof does not work on SBCL for Windows
sbcl --non-interactive --load scripts/profile-pipeline.lisp

# the soak test: SBCL; exits with status 1 if the retained memory grows
sbcl --non-interactive --load scripts/soak-pipeline.lisp
```

The tests that keep the optimized code equal to the plain code are in `tests/performance.lisp` and run with
the rest of the suite. To see them catch something, change a comparison in `cell=` and run the suite.

## Text that is not ASCII

The fast path for writing strings (change 3 above) was later widened from printable ASCII to every
character that is one column wide and never joins a neighbour into one grapheme: accented Latin,
Greek, Cyrillic, common punctuation, arrows, box drawing, blocks and braille. Writing a full 200x60
screen, on the same machine:

| Text | Before | After |
|---|---:|---:|
| Accented Latin | 1.98 ms, 2.7 MB | 0.11 ms, nothing consed |
| Box drawing | 2.56 ms, 2.9 MB | 0.10 ms, nothing consed |

Wide characters, emoji and combining marks still take the grapheme path.
