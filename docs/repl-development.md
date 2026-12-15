# Developing a TUILISP application from the REPL

This is what the Lisp side of TUILISP is for: start an application, look at its state from the
REPL, redefine the function that draws it and see the new interface on the next frame, change what a
key does without restarting, and survive your own mistakes. It needs the `tuilisp-app` system; the
core `tuilisp` has the macros, the protocol and the conditions, but no threads.

Contents: [the shape of an application](#the-shape-of-an-application) ·
[start it](#start-it) · [inspect it](#inspect-it) · [change it while it runs](#change-it-while-it-runs) ·
[send it messages and change its state](#send-it-messages-and-change-its-state) ·
[errors](#errors) · [Slime and Sly](#slime-and-sly) · [threads and locks](#threads-and-locks) ·
[what does not hot-reload](#what-does-not-hot-reload) · [limitations](#limitations) ·
[testing without a terminal](#testing-without-a-terminal) · [what was verified](#what-was-verified)

## The shape of an application

An application is a state class with three generic functions, after The Elm Architecture:

```lisp
(defpackage #:demo (:use #:cl #:tuilisp))
(in-package #:demo)

(define-app counter
    ((count 0))                                    ; slots of the state, with defaults
  (:update (state message)                         ; message: a key, a mouse event, anything sent
    (key-case message
      (#\q :quit)                                  ; returning :quit ends the application
      ((:up #\+) (incf count))
      ((:down #\-) (decf count))))
  (:view (state frame)                             ; draw the state; do not change it
    (render-widget frame (format nil "Count: ~D" count) (frame-area frame))))
```

`define-app` defines the class `counter`, a constructor `make-counter`, accessors `counter-count`, and
methods of `app-update` and `app-view` (also `app-init`, `app-subscriptions` and `app-minimum-size` if
you give `:init`, `:subscriptions` and `:minimum-size`). The slots are variables inside the bodies. The
view is called through the generic function on every frame, so everything below follows from
redefining those methods.

## Start it

The loop takes the terminal, so it needs a terminal of its own; the REPL cannot share it. The setup
that works is two terminals:

```sh
# terminal A: the application and a Swank server, nothing reads its stdin but the application
sbcl --load ~/quicklisp/setup.lisp --eval '(ql:quickload (list :tuilisp-app :swank))' \
     --load demo.lisp \
     --eval '(swank:create-server :port 4005 :dont-close t)' \
     --eval '(tuilisp-app:start-app (quote demo::counter))' \
     --eval '(loop (sleep 1))'
```

```
;; terminal B / Emacs
M-x slime-connect RET localhost RET 4005 RET
```

(With Sly, use `slynk:create-server` and `sly-connect`.) The application is now drawn on terminal A
and the REPL in Emacs is free. A plain `M-x slime` cannot show the interface: the Lisp process it
starts has no terminal. For quick experiments in a single terminal, `(start-app ...)` from a bare
`sbcl` REPL also works, but typing at the REPL and the application's keys would both read the same
keyboard; use the two-terminal setup for real work, or run the application on a test backend
(see [testing without a terminal](#testing-without-a-terminal)) when you only want to look at the
screen as text.

`start-app` returns the application object, starts the loop in a new thread and returns once the
terminal is ready (or signals the error that stopped it). `run-app` is the same loop in the current
thread, for a program's `main`. The most recent application is `*current-app*`.

```lisp
(defparameter *app* (tuilisp-app:start-app 'demo::counter :mouse t))
```

Options (full list in the docstring of `run-app`): `:refresh` (seconds between frames when nothing
happens, 0.1; `nil` draws only on change), `:too-small`, `:widget-errors`, `:errors`, `:mouse`,
`:paste`, `:focus`, `:viewport`, `:name`, and `:backend` and `:events` to run on a test backend.

## Inspect it

```lisp
(tuilisp-app:inspect-app *app*)
;; COUNTER: running
;;   thread TUILISP COUNTER
;;   frames 212, queued 0, refresh 0.1, poll 0.05
;;   policies: too small :wait, widget errors :placeholder, errors :panel
;;   state, a DEMO::COUNTER:
;;     count = 3
;;   no errors
;;   screen:
;;     |Count: 3

(tuilisp-app:app-state *app*)         ; the state object: (describe it), (inspect it), counter-count
(tuilisp-app:app-screen *app*)        ; the screen as a list of strings
(tuilisp-app:app-errors *app*)        ; the errors the loop caught (condition objects included)
(tuilisp-app:list-apps)               ; everything that runs
(tuilisp-app:inspect-in-emacs *app*)  ; the inspector of Emacs, if Slime or Sly is connected
```

`app-screen` works with any backend: it is the text of the last frame, so you can look at an
application that runs in another window from the REPL.

## Change it while it runs

Evaluate a new definition (`C-c C-c` in Emacs, or paste it) and look at the other terminal. The next
frame uses it: the frame refreshes every 0.1 seconds by default, with no key press, and the terminal
is sent only the cells that changed, so an unchanged screen costs nothing. The state is kept.

**Redefine the view:**

```lisp
(defmethod tuilisp:app-view ((state counter) frame)
  (with-layout (:vertical 1 (:fill 1) :in frame) (header body)
    (render-widget frame (styled "== counter ==" :cyan :bold) header)
    (render-widget frame (format nil "Count: ~D" (counter-count state)) body)))
```

**Change what a key does:** redefine `app-update` (or the whole `define-app`); the next key
uses it:

```lisp
(defmethod tuilisp:app-update ((state counter) message)
  (key-case message
    (#\q :quit)
    (#\+ (incf (counter-count state) 10))))
```

**Add a slot** by evaluating `define-app` again with the new slot. The state object that is running is
updated in place by CLOS (`update-instance-for-redefined-class`): old slots keep their values, new
ones get their defaults.

```lisp
(define-app counter
    ((count 0) (increment 5 :doc "Added while running."))    ; running state now has INCREMENT = 5
  ...)
```

**Change a widget** defined with `define-widget`, or a style defined with `define-style`, by
evaluating it again: both are redefinable (`define-style` is a `defparameter`). If the style is read in
the view (as `*alert-style*`, not copied into a widget stored in the state), the colors change on
the next frame.

**Pass functions by symbol**: `(start-app state :view 'render-counter)` calls `render-counter` through
its symbol on every frame, so a plain `defun` redefinition works too; with `#'render-counter` it
would not.

Other settings are plain accessors that you can set while it runs: `(setf
(app-refresh-interval app) 1)`, `(setf (app-widget-error-policy app) :skip)`.

## Send it messages and change its state

```lisp
(tuilisp-app:app-send *app* (tuilisp:key-event #\+))        ; type a key
(tuilisp-app:app-send *app* :reload-config :wait t)         ; any object; wait for the frame
(tuilisp-app:app-redraw *app* :wait t)                      ; draw now
```

`app-send` puts the message in a queue; the loop hands it to `app-update` on its next turn (at most
0.05 seconds later). With `:wait t` it returns once the message was handled and a frame was drawn.
To change the state directly, hold the lock:

```lisp
(tuilisp-app:with-app-state ((state *app*))
  (setf (counter-count state) 100))          ; a redraw is requested afterwards

(setf (tuilisp-app:app-state *app*) (make-counter :count 7))   ; replace the object
(tuilisp-app:reset-app *app*)                                   ; a fresh state, APP-INIT again
```

Timers are part of the protocol: `(:subscriptions (state) '((1 :tick)))` sends `:tick` to `app-update`
every second, and, being a function of the state, can start and stop timers by changing it.

Stop it with `(tuilisp-app:stop-app *app*)` (also `q`/Ctrl+C, or `:quit` from `app-update`). The loop
restores the terminal as it ends.

## Errors

None of these kills the loop or leaves the terminal raw. The loop catches them, records them and
goes on; this is what the REPL sees.

| Where | What happens by default | Where to look |
|---|---|---|
| a widget's `render` signals | `widget-render-error`; the widget is replaced by a red box with the message, the rest of the view is drawn | `(app-errors)`, kind `:widget` |
| the view signals | the frame shows a panel "Error in the view" with the message; the next frame tries the view again, so redefining it recovers | kind `:view` |
| `app-update` signals | the message is dropped, the loop goes on | kind `:update`, with the message |
| the terminal is smaller than `app-minimum-size` | `terminal-too-small`; a message "Terminal too small / now 10x3 / need 40x10" instead of the view; resizing brings the view back | none (it is not a failure) |
| the terminal itself fails (I/O) | recorded as `:frame`; after 50 failed frames in a row the loop ends | kind `:frame` |

The same failure many times in a row is one entry with a count. `(app-errors app)` gives `app-failure`
objects with the condition inside: `(tuilisp-app:app-failure-condition (tuilisp-app:app-last-error))`
is a condition you can `describe` or `inspect`.

The conditions have restarts, which a policy or a debugger can use:

| Condition | Restarts |
|---|---|
| `terminal-too-small` (from `require-minimum-size`) | `use-minimum-size` (draw clipped), `wait-for-resize` (show the message) |
| `widget-render-error` (from `render-guarded`, used by `render-widget` while `*render-guard*` is true) | `skip-widget`, `render-placeholder`, `retry` |
| inside the loop | `skip-message` (drop the message), `show-error-panel` (draw the panel), `restore-terminal` (leave the application and restore the terminal) |

The policies choose what happens, and are keywords or functions of the condition:

```lisp
(start-app 'counter :too-small :use-minimum          ; draw clipped instead of the message
                    :widget-errors :skip              ; draw nothing for a failed widget
                    :errors :debugger)                ; let the debugger see view and update errors
```

With `:errors :debugger` an error in `app-update` or in the view is not caught; the debugger of the
loop's thread opens (under Slime or Sly, in Emacs) with the restarts above, `skip-message`,
`show-error-panel` and `restore-terminal`, in addition to what the debugger offers. This is the mode
for stepping through a bug; the terminal of the application shows the last frame while you do. Use
`restore-terminal` from the debugger to give the terminal back. A function policy runs in the
thread of the loop and may invoke a restart: `:widget-errors (lambda (c) (invoke-restart
'skip-widget))`.

## Slime and Sly

- Connect to a running process instead of starting the application from Emacs (see
  [start it](#start-it)). `slime-connect` / `sly-connect`.
- `C-c C-c` on a `define-app`, `defmethod`, `define-widget` or `define-style` form recompiles it into
  the running image; the next frame uses it. `C-c C-k` (the whole file) does the same for everything
  in it.
- `(tuilisp-app:inspect-in-emacs *app*)` opens the application object in the Emacs inspector; it
  looks `swank:inspect-in-emacs` or `slynk:inspect-in-emacs` up at run time (so there is no
  dependency on either) and falls back to `inspect-app`. In the inspector `app-state` is one step
  away. This hook was written from the documentation and is **not verified**: neither Swank nor
  Slynk was loaded in any test.
- The debugger that opens for `:errors :debugger` is the one of the loop's thread, so it is
  per-thread: the REPL thread keeps working.

## Threads and locks

The loop runs in one thread and holds the application lock (`app-lock`, a recursive lock) while it
calls `app-update` and while it draws a frame, and not while it waits for input. Rules:

- Reading the state from the REPL is safe in the sense that it cannot crash anything; what you read
  may be half-way through an update if you do not hold the lock.
- To change the state, use `app-send` (the loop does the change) or `with-app-state` (you do it with
  the lock held). Setting slots of `(app-state app)` without either is allowed, since it is an
  ordinary object, but a frame being drawn at that moment can see the change half done.
- Keep the body of `with-app-state` short: the loop waits for it, and so does drawing.
- The view must not change the state, and must not call `app-send` expecting an immediate effect:
  messages are handled on the next turn.
- Redefinitions need no lock; the implementation's own locks make a `defmethod` atomic for the
  dispatching code.

## What does not hot-reload

Be honest with yourself about these before you blame the library:

- **Structures.** `defstruct` redefinition with different slots is an error or undefined behaviour
  on most implementations. Keep the state and your widgets in classes (`define-app`,
  `define-widget`) and keep `defstruct` for things that do not change.
- **Slot defaults of existing objects.** A changed default affects the new objects only. A
  removed slot loses its value; a new slot gets its default.
- **Methods that you deleted from the source.** `define-app` redefines the methods it contains; a
  method (say `:subscriptions`) that an older version had and the new one does not stays defined
  until you `remove-method` it or restart.
- **Macros.** If you change a macro (or `with-layout`, `define-style` expansions), the functions that
  used it keep the old expansion until you re-evaluate them.
- **Inlined and constant code.** Functions declared `inline`, `defconstant`, and `load-time-value`
  results are not re-read.
- **`defvar` and `defparameter`.** `defvar` does not reassign a bound variable; use `defparameter` or
  `define-style`, or `setf` it.
- **Closures that you passed.** `:view #'f` and `:view (lambda ...)` capture the function; `:view 'f`
  does not.
- **State that is not in the state object.** Special variables, caches and widgets you built once
  and stored (for example a `list-widget` built at start-up) keep what they had. Build widgets in the
  view, which is cheap, or keep their state (not the widget) in the state object.
- **Terminal modes.** `:mouse`, `:paste`, `:focus` and `:viewport` are set when the terminal is taken;
  changing them needs a restart of the application (stop and start, the state can be kept:
  `(start-app (app-state old) ...)`).
- **An infinite loop in the view or an update** blocks the loop and holds the lock. `(stop-app app
  :force t)` destroys the thread as a last resort; on SBCL that unwinds and restores the terminal; on
  other implementations check `destroy-thread` before relying on it.

## Limitations

- **One terminal, one reader.** The loop reads the keyboard of the terminal it runs on. A REPL on the
  same terminal would read the same keys; see [start it](#start-it) for the two-terminal setup.
- **Refresh costs a little.** With the default `:refresh 0.1` an idle application runs the view ten
  times a second, which is how a redefinition shows without a key press. A view that is expensive
  (a big canvas) should set a longer `:refresh`, or `nil` and call `app-redraw` after redefining.
- **Message latency** is up to the poll interval (`:poll`, 0.05 s) because the loop waits in the
  event source, which cannot be woken from another thread portably.
- **The debugger mode is for development.** With `:errors :debugger` and no debugger attached (a
  `--non-interactive` image), the first error ends the thread; the terminal is still restored.
- **No cross-process control.** There is no socket protocol; use Swank or Slynk.
- **Implementations.** `tuilisp-app` needs threads, through Bordeaux-Threads, and `tuilisp-ansi`
  (CFFI) for a real terminal. It was written and tested on SBCL; the core `tuilisp` stays portable
  ANSI Common Lisp and is tested on SBCL, CCL and ECL in CI, but `tuilisp-app` is not part of that CI.
  On CCL it should work (threads, CFFI); on ECL it needs a build with threads. Neither was tried.
  Mezzano has no `tuilisp-app`: its backend works with the core and `define-app`, with a loop of
  your own.
- **Windows.** The loop uses the Windows console of `tuilisp-ansi` from a thread other than the main
  one. The headless tests pass on Windows; an interactive session in Windows Terminal was **not** run.

## Testing without a terminal

The test backend gives an application a screen in memory, and `app-screen` reads it, so hot reloading
and errors can be tested as plain code. This is what the test suite of `tuilisp-app` does, with an
application that runs in its thread:

```lisp
(let ((app (tuilisp-app:start-app 'counter :backend (tuilisp:make-test-backend 40 6)
                                           :refresh 0.02)))
  (unwind-protect
       (progn
         (tuilisp-app:app-send app (tuilisp:key-event #\+) :wait t)
         (print (tuilisp-app:app-screen app))                   ; ("Count: 1" "" ...)
         (eval '(defmethod tuilisp:app-view ((state counter) frame) ...))   ; redefine
         (tuilisp-app:app-wait-for-frame app)
         (print (tuilisp-app:app-screen app)))
    (tuilisp-app:stop-app app)))
```

Run the tests of the system with

```sh
sbcl --non-interactive --load scripts/run-app-tests.lisp < /dev/null
```

The core tests (`scripts/run-tests.lisp`) cover the macros and the conditions.
`tools/pty/drive-app.py` runs a real application in a pseudo-terminal under Linux (see the
docstring): it types keys, redefines the view through a file the application loads, resizes the
window, quits, and checks the screen and the terminal modes.

## What was verified

| What | How |
|---|---|
| Hot reload of view, update, class (new slot), `define-widget`, `define-style`, a function given by symbol; errors in the view, update and widgets; the too-small terminal; policies; restarts; timers; messages; inspection | `tuilisp-app/tests` (160 checks) on SBCL, Windows and Linux, with the test backend |
| The same loop on a real terminal: raw mode, alternate screen, keys, a resized window, a redefined view and update method, quit and restore | `tools/pty/drive-app.py`, SBCL on Linux (WSL) in a pseudo-terminal |
| Windows Terminal, macOS, CCL, ECL, Mezzano for `tuilisp-app`; Swank and Slynk hooks; any real Emacs session | **not verified** |
