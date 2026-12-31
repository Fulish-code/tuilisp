# The REPL

`tuilisp-repl` is a Lisp REPL drawn with TUILISP. It edits several lines at once, indents them,
completes symbols, keeps a history, and evaluates in a thread of its own: the screen stays alive,
output appears as it is written, and Ctrl+C stops an endless loop. An error, a `break` or a call to
the debugger is printed in red and you are back at the prompt.

## Open it

From a shell, in the root of the repository (the dependencies come from Quicklisp):

```sh
sbcl --load scripts/repl.lisp
```

From a Lisp that already runs in a terminal:

```lisp
(ql:quickload "tuilisp-repl")
(tuilisp-repl:repl)
```

It needs a real terminal; the `*inferior-lisp*` buffer of an editor is not one.

| Keyword | What it does | Default |
|---|---|---|
| `:package` | the package to start in | `"COMMON-LISP-USER"` |
| `:history-file` | where the inputs are kept between sessions, or `nil` | `~/.tuilisp-repl-history` |
| `:mouse` | scroll with the wheel (then hold Shift to select text) | `nil` |

## Keys

| Key | What it does |
|---|---|
| Enter | evaluate; a new indented line while a form is open |
| Ctrl+O, Ctrl+J, Alt+Enter | new line (some terminals keep Alt+Enter for full screen) |
| Tab | complete the symbol before the cursor |
| Up, Down | move between the lines of the input, then through the history |
| Ctrl+P, Ctrl+N | history |
| Ctrl+R | the previous input that contains what is typed; press again for older ones |
| Ctrl+A, Ctrl+E, Home, End | start and end of the line |
| Ctrl+Left, Ctrl+Right | move by words |
| Ctrl+Home, Ctrl+End | start and end of the whole input |
| Ctrl+W, Ctrl+U, Ctrl+K | erase a word, to the start, to the end |
| PageUp, PageDown | scroll |
| Ctrl+C | interrupt the evaluation, or clear the input |
| Ctrl+L | clear the screen |
| Ctrl+D | leave |

`:help`, `:clear` and `:quit` work as commands, `:load FILE` loads a Lisp file `:time FORM` times a form and `:describe NAME`
describes what a symbol names. `*`, `**`, `+`, `/`, `-` and `*package*` work as in
any REPL.

`:save FILE` writes what is on the transcript to a file; it never replaces one.

## Inside your own application

`tuilisp-repl/core` is portable ANSI Common Lisp that depends only on `tuilisp`. A REPL is an
object; give it the events, draw it in any area, and put the cursor where it says:

```lisp
(defvar *repl* (tuilisp-repl:make-repl :package "MY-APP"))

;; in the update of your application
(tuilisp-repl:repl-handle-event *repl* event)   ; :quit, t or nil

;; in the view
(render-widget frame (tuilisp-repl:make-repl-view :repl *repl*) area)
(when (tuilisp-repl:repl-cursor *repl*)
  (set-cursor-position frame (tuilisp-repl:repl-cursor *repl*)))
```

Embedded this way, an input is evaluated by the thread that handles the event, so the application
waits for it, and Ctrl+C has nothing to interrupt. Only `tuilisp-repl:repl` evaluates in a thread
of its own.

`repl-evaluate` runs a string as if it had been typed, `repl-print` adds text to the transcript,
and `repl-transcript`, `repl-history`, `repl-text`, `repl-set-text`, `repl-package` and
`repl-clear` read and change it.

`examples/live.lisp` is a whole application built this way: a REPL beside a panel that you redefine
while it runs. `examples/new-year.lisp` does the same with moving objects: its fireworks are CLOS
instances, so a method added at the prompt changes the ones that are already flying.

## Limits

- What threads that you start yourself write to `*standard-output*` goes straight to the terminal,
  not to the transcript. Ctrl+L redraws.
- Reading from `*standard-input*` in evaluated code finds the end of the input.
- There is no debugger with restarts and backtraces yet: an error prints its type and report.
- The transcript keeps the last 5000 lines.
