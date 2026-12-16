# Tutorial: from zero to a to-do list

This tutorial takes you from an empty directory to a to-do list that runs in the terminal, in
small steps. The Lisp blocks that are followed by a screen were run on SBCL with the test backend,
which keeps the screen in memory instead of drawing it, so the screens you see are what the
programs printed. `examples/todo.lisp` is the file that the test suite loads and drives. The shell
commands and `run-todo.lisp` in section 6 start the program on a real terminal, which a test
cannot do; see the notes there on what was verified.

Contents: [1. Install](#1-install) · [2. Hello, world](#2-hello-world) ·
[3. Layout and widgets](#3-layout-and-widgets) · [4. Input and the counter](#4-input-and-the-counter) ·
[5. A to-do list](#5-a-to-do-list) · [6. Running it on Windows and Linux](#6-running-it-on-windows-and-linux) ·
[7. The REPL workflow](#7-the-repl-workflow) · [8. Where to go next](#8-where-to-go-next)

## 1. Install

TUILISP needs a Common Lisp implementation and [Quicklisp](https://www.quicklisp.org) (or just ASDF
if you install the few dependencies yourself). SBCL 2.x is the implementation the library is
developed and tested on. CCL and ECL are targets: the core avoids implementation-specific code and a CI workflow for them
is in the repository, but the test suite has so far been run locally on SBCL only, so treat the
others as untested. See [install.md](install.md) for the details.

Put the project where ASDF can find it. With Quicklisp, that is `local-projects`:

```sh
cd ~/quicklisp/local-projects
git clone https://github.com/Fulish-code/tuilisp
```

(or copy the directory there). Without Quicklisp's `local-projects`, tell ASDF where the project is:

```lisp
(push #p"/path/to/tuilisp/" asdf:*central-registry*)
```

Then load it. The core system `tuilisp` has no dependencies; `tuilisp-app`, which runs applications
in a thread, needs `tuilisp-ansi` (the real-terminal backend) and `bordeaux-threads`, and Quicklisp
fetches those:

```lisp
(ql:quickload '("tuilisp" "tuilisp-app"))
(tuilisp:version)
```

```text
"0.10.0"
```

## 2. Hello, world

TUILISP is immediate-mode: on every frame you describe the whole screen, and the library compares it
with the previous frame and sends only the differences. A *widget* is a value that knows how to draw
itself in a rectangle (an *area*) of the *frame*. A string is already a widget.

To see the results as text, draw on a test backend, a screen that lives in memory:

```lisp
(defpackage #:tutorial (:use #:cl #:tuilisp))
(in-package #:tutorial)

(defun show (lines)
  (format t "~{|~A|~%~}" lines))

(let ((backend (make-test-backend 24 3)))
  (with-terminal (terminal backend)
    (draw terminal (lambda (frame)
                     (render-widget frame "Hello, TUILISP!" (frame-area frame)))))
  (show (test-backend-lines backend)))
```

```text
|Hello, TUILISP!         |
|                        |
|                        |
|┌Greeting──────────────┐|
```

`make-test-backend` makes a screen of 24 columns by 3 rows, `with-terminal` puts a terminal on it
and `draw` calls your function with a frame. `render-widget` draws a widget in an area, here the whole
frame (`frame-area`). The output is the screen, one string per row (`test-backend-lines`).

Widgets are values built by functions. Text with a style, inside a block with a border and a title:

```lisp
;; styled and in a block
(let ((backend (make-test-backend 24 5)))
  (with-terminal (terminal backend)
    (draw terminal
          (lambda (frame)
            (render-widget frame
                           (paragraph (line "Hello, TUILISP!" :style (style :fg :yellow :add-modifier :bold))
                                      :block (bordered-block :titles '("Greeting"))
                                      :alignment :center)
                           (frame-area frame)))))
  (show (test-backend-lines backend)))
```

```text
|│    Hello, TUILISP!   │|
|│                      │|
|│                      │|
|└──────────────────────┘|

```

`paragraph` wraps text, `line` makes a line of styled text, `style` makes a style and
`bordered-block` makes a block with all its borders. On a real terminal the text is bold and
yellow; `examples/hello.lisp` draws on the terminal with `with-ansi-terminal` instead of the test
backend, and everything else is the same.

## 3. Layout and widgets

An area is split with `with-layout`: the direction, a constraint for each part, and the area to
split (`:in`, a rect or a frame). The names that follow are bound to the parts. Constraints are
numbers (a fixed size), `(:fill n)` (a share of what is left), `(:percentage n)` and more
(`(:min n)`, `(:max n)`, `(:ratio a b)`):

```lisp
(defpackage #:tutorial (:use #:cl #:tuilisp))
(in-package #:tutorial)
(defun show (lines) (format t "~{|~A|~%~}" lines))

(defun draw-dashboard (frame)
  (with-layout (:vertical 3 (:fill 1) 1 :in frame) (title body footer)
    (render-widget frame
                   (paragraph "Dashboard" :block (bordered-block) :alignment :center)
                   title)
    (with-layout (:horizontal (:percentage 40) (:fill 1) :in body) (left right)
      (render-widget frame
                     (make-list-widget '("inbox" "sent" "drafts")
                                       :block (bordered-block :titles '("Folders")))
                     left)
      (render-widget frame
                     (make-gauge :percent 65 :block (bordered-block :titles '("Disk")))
                     right))
    (render-widget frame (paragraph "q quits" :style (style :fg :dark-gray)) footer)))

(let ((backend (make-test-backend 40 10)))
  (with-terminal (terminal backend)
    (draw terminal #'draw-dashboard))
  (show (test-backend-lines backend)))
```

```text
|┌──────────────────────────────────────┐|
|│               Dashboard              │|
|└──────────────────────────────────────┘|
|┌Folders───────┐┌Disk──────────────────┐|
|│inbox         ││██████████████        │|
|│sent          ││██████████████        │|
|│drafts        ││█████████65% █        │|
|│              ││██████████████        │|
|└──────────────┘└──────────────────────┘|
|q quits                                 |
```

The three rows are a title of height 3, a body that takes what is left and a footer of one row. The
body is split again, 40% and the rest. `make-list-widget` and `make-gauge` are two of the widgets
(there are also tables, tabs, scrollbars, sparklines, bar charts, charts, a canvas and a calendar:
see [reference.md](reference.md)).

## 4. Input and the counter

A program that reacts to keys has a *state*, a function that changes it when a *message* arrives
(a key, a mouse event, a resize) and a function that draws it. `define-app` defines the three
together, after The Elm Architecture. The slots of the state are variables inside the bodies:

```lisp
(defpackage #:tutorial (:use #:cl #:tuilisp))
(in-package #:tutorial)
(defun show (lines) (format t "~{|~A|~%~}" lines))

(define-app counter
    ((count 0))
  (:update (state message)
    (key-case message
      (#\q :quit)
      ((:up #\+) (incf count))
      ((:down #\-) (decf count))))
  (:view (state frame)
    (render-widget frame
                   (paragraph (format nil "Count: ~D" count)
                              :block (bordered-block :titles '("Counter")))
                   (frame-area frame))))

(let ((app (tuilisp-app:start-app 'counter :backend (make-test-backend 20 3) :refresh nil)))
  (unwind-protect
       (progn
         (tuilisp-app:app-send app (key-event #\+))
         (tuilisp-app:app-send app (key-event :up) :wait t)
         (show (tuilisp-app:app-screen app))
         (print (counter-count (tuilisp-app:app-state app)))
         (terpri))
    (tuilisp-app:stop-app app)))
```

```text
|┌Counter───────────┐|
|│Count: 2          │|
|└──────────────────┘|
2
```

The state class is `counter`, with the slot `count`, a constructor `make-counter` and an accessor
`counter-count`. `:update` runs for every message. `key-case` picks the clause for the key, and a
clause that returns `:quit` ends the application. `:view` draws the state; it must not change it.

`start-app` runs the application in a thread of its own, so the REPL stays free, and returns an
object that you can talk to: `app-send` types a key, `app-screen` is the screen as text, `app-state` is
the state and `stop-app` ends it. Here it runs on a test backend; with no `:backend` it takes the
terminal. `tuilisp-app:run-app` is the same loop in the current thread, which is what a program's
`main` calls (`examples/counter-idiomatic.lisp` has the counter with mouse clicks too).

## 5. A to-do list

The to-do list is `examples/todo.lisp`. It has a list of tasks, a selection, a line to type a new task
in, and two modes: browsing and adding. Here is the whole file:

```lisp
;;;; examples/todo.lisp
;;;;
;;;; A to-do list: a list of tasks with a selection, a line of text entry for new tasks and a
;;;; help line. It is the application of docs/tutorial.md. Up and down (or k and j) move, space
;;;; toggles a task, a adds one (type, Enter to keep it, Escape to give up), d deletes one and
;;;; q quits. Needs tuilisp-app (and so tuilisp-ansi):
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/todo.lisp \
;;;;        --eval '(tuilisp-todo:main)' --eval '(quit)'

(defpackage #:tuilisp-todo
  (:use #:cl #:tuilisp)
  (:export #:main #:todo))

(in-package #:tuilisp-todo)

(defun task-line (task)
  "The line of the list for TASK, a cons of its text and whether it is done."
  (if (cdr task)
      (line (format nil "[x] ~A" (car task)) :style (style :fg :dark-gray))
      (line (format nil "[ ] ~A" (car task)))))

(defun select-after-removal (list-state count)
  "Keep the selection of LIST-STATE inside a list of COUNT tasks."
  (list-state-select list-state (and (plusp count)
                                     (min (or (list-state-selected list-state) 0)
                                          (1- count)))))

(define-app todo
    ((tasks (list (cons "Read the tutorial" t)
                  (cons "Write a to-do list" nil)
                  (cons "Redefine its view from the REPL" nil)))
     (list-state (make-list-state :selected 0))
     (mode :browse)
     (entry ""))
  (:minimum-size 30 8)
  (:update (state message)
    (ecase mode
      (:browse
       (key-case message
         (#\q :quit)
         ((:down #\j) (list-state-select-next list-state))
         ((:up #\k) (list-state-select-previous list-state))
         (#\space (let* ((index (list-state-selected list-state))
                         (task (and index (nth index tasks))))
                    (when task (setf (cdr task) (not (cdr task))))))
         (#\a (setf mode :add entry ""))
         (#\d (let ((index (list-state-selected list-state)))
                (when (and index (< index (length tasks)))
                  (setf tasks (append (subseq tasks 0 index) (nthcdr (1+ index) tasks)))
                  (select-after-removal list-state (length tasks)))))))
      (:add
       (key-case message
         (:escape (setf mode :browse))
         (:enter (when (plusp (length (string-trim " " entry)))
                   (setf tasks (append tasks (list (cons entry nil))))
                   (list-state-select list-state (1- (length tasks))))
                 (setf mode :browse))
         (:backspace (when (plusp (length entry))
                       (setf entry (subseq entry 0 (1- (length entry))))))
         (t (when (and (key-event-p message) (characterp (key-event-code message))
                       (eq (key-event-kind message) :press))
              (setf entry (concatenate 'string entry (string (key-event-code message))))))))))
  (:view (state frame)
    (with-layout (:vertical (:fill 1) 3 1 :in frame) (body input help)
      (render-stateful-widget
       frame
       (make-list-widget (mapcar #'task-line tasks)
                         :block (bordered-block :titles (list "To do"))
                         :highlight-style (style :fg :black :bg :cyan)
                         :highlight-symbol "> ")
       body list-state)
      (render-widget frame
                     (paragraph (if (eq mode :add) entry "")
                                :block (bordered-block :titles (list "New task")))
                     input)
      (when (eq mode :add)
        (set-cursor-position frame (+ (rect-x input) 1 (length entry)) (+ (rect-y input) 1)))
      (render-widget frame
                     (paragraph (if (eq mode :add)
                                    "Enter keep   Escape cancel"
                                    "up/down move   space toggle   a add   d delete   q quit")
                                :style (style :fg :dark-gray))
                     help))))

(defun main ()
  "Run the to-do list on the terminal."
  (tuilisp-app:run-app 'todo))
```

How it works:

- **State.** `tasks` is a list of `(text . done)` conses, `list-state` remembers which row is
  selected and how far the list is scrolled, `mode` is `:browse` or `:add`, and `entry` is the text
  being typed.
- **Selection.** `list-state-select-next` and `list-state-select-previous` move the selection and
  the list scrolls to keep it in view when it is drawn. `render-stateful-widget` draws the list and
  updates `list-state` with what it found out about the area.
- **Keys.** `key-case` in the browsing mode handles movement, space (toggle), `a` (add), `d`
  (delete) and `q`. In the adding mode, Enter keeps the task, Escape gives up, Backspace erases and
  the `t` clause takes any other key: a printable character is appended to `entry`.
- **Cursor.** While adding, `set-cursor-position` shows the terminal cursor after the typed text.
- **Layout.** The view splits the frame into the list, a three-row box for the new task and one row
  of help.

Run it on the test backend and look at it. The helper `type-text` sends one key for each character:

```lisp
(load "examples/todo.lisp")
(in-package #:tuilisp-todo)
(defun show (lines) (format t "~{|~A|~%~}" lines))
(defun type-text (app text)
  (loop for char across text do (tuilisp-app:app-send app (key-event char))))

(defvar *app*
  (tuilisp-app:start-app 'todo :backend (make-test-backend 60 12) :refresh nil))

(tuilisp-app:app-redraw *app* :wait t)
(show (tuilisp-app:app-screen *app*))
```

The first screen is the list as it starts, with the first task done and selected:

```text
|┌To do─────────────────────────────────────────────────────┐|
|│> [x] Read the tutorial                                   │|
|│  [ ] Write a to-do list                                  │|
|│  [ ] Redefine its view from the REPL                     │|
|│                                                          │|
|│                                                          │|
|│                                                          │|
|└──────────────────────────────────────────────────────────┘|
|┌New task──────────────────────────────────────────────────┐|
|│                                                          │|
|└──────────────────────────────────────────────────────────┘|
|up/down move   space toggle   a add   d delete   q quit     |
```

Now type some keys: down and space (the second task is done), `a`, "Buy milk" and Enter, then `a`
and "Call Ana" without Enter:

```lisp
(tuilisp-app:app-send *app* (key-event :down))
(tuilisp-app:app-send *app* (key-event #\space))
(tuilisp-app:app-send *app* (key-event #\a))
(type-text *app* "Buy milk")
(tuilisp-app:app-send *app* (key-event :enter))
(tuilisp-app:app-send *app* (key-event #\a))
(type-text *app* "Call Ana")
(tuilisp-app:app-redraw *app* :wait t)
(show (tuilisp-app:app-screen *app*))
```

```text
|┌To do─────────────────────────────────────────────────────┐|
|│  [x] Read the tutorial                                   │|
|│  [x] Write a to-do list                                  │|
|│  [ ] Redefine its view from the REPL                     │|
|│> [ ] Buy milk                                            │|
|│                                                          │|
|│                                                          │|
|└──────────────────────────────────────────────────────────┘|
|┌New task──────────────────────────────────────────────────┐|
|│Call Ana                                                  │|
|└──────────────────────────────────────────────────────────┘|
|Enter keep   Escape cancel                                  |
```

(The list scrolled so that the selected row stays in view: the area has room for three rows.) The
test suite does the same in `tests/app-examples.lisp`.

## 6. Running it on Windows and Linux

The terminal backend, `tuilisp-ansi`, uses termios through libc on Unix and the kernel32 console API
on Windows, and needs `cffi`, `babel` and `trivial-gray-streams` (Quicklisp fetches them). Put the
commands in a file, which avoids the quoting differences between shells. `run-todo.lisp`:

```lisp
(load "~/quicklisp/setup.lisp")
(push #p"/path/to/tuilisp/" asdf:*central-registry*)
(ql:quickload "tuilisp-app")
(load "/path/to/tuilisp/examples/todo.lisp")
(tuilisp-todo:main)
(uiop:quit)
```

Then:

```sh
sbcl --load run-todo.lisp
```

On Linux this is a terminal such as xterm, GNOME Terminal or the Linux console. On Windows use a
Windows Terminal or console window and write the paths as `C:/Users/you/tuilisp/` (forward slashes
work in Lisp); `~` is your user directory. `run-app` puts the terminal in raw mode on an alternate
screen and puts everything back when the application ends, also after an error. `q` quits and so does
Ctrl+C.

What was verified: the tests of the application loop run on Windows and Linux with the test backend,
and a running application was driven on Linux in a pseudo-terminal. An interactive session of the
to-do list in Windows Terminal was not run for this tutorial, and macOS, CCL and ECL were not tried
([repl-development.md](repl-development.md) lists what was verified).

## 7. The REPL workflow

The point of running the application in a thread is that you can change it while it runs. Everything
you evaluate takes effect on the next frame, and the state is kept. Here, a new view for the to-do
list, which counts the open tasks, uses another highlight symbol and leaves out the entry box, is
defined while the application runs, followed by a redraw:

```lisp
(defmethod tuilisp:app-view ((state todo) frame)
  (with-slots (tasks list-state) state
    (render-stateful-widget
     frame
     (make-list-widget (mapcar #'task-line tasks)
                       :block (bordered-block
                               :titles (list (format nil "To do (~D open)"
                                                     (count nil tasks :key #'cdr))))
                       :highlight-symbol "* ")
     (frame-area frame)
     list-state)))
(tuilisp-app:app-redraw *app* :wait t)
(show (tuilisp-app:app-screen *app*))
```

and the screen, with the same state and the new view:

```text
|┌To do (2 open)────────────────────────────────────────────┐|
|│  [x] Read the tutorial                                   │|
|│  [x] Write a to-do list                                  │|
|│  [ ] Redefine its view from the REPL                     │|
|│* [ ] Buy milk                                            │|
|│                                                          │|
|│                                                          │|
|│                                                          │|
|│                                                          │|
|│                                                          │|
|│                                                          │|
|└──────────────────────────────────────────────────────────┘|
```

(In a real session you type the `defmethod` at the REPL, or press `C-c C-c` on it in Emacs.) The same works for `app-update`, for
`define-app` itself (a new slot is added to the running state), for `define-widget` and for
`define-style`. [repl-development.md](repl-development.md) covers the two-terminal setup with Slime or
Sly, `inspect-app`, what happens when your code signals an error (the loop keeps going and shows an
error panel instead of dying) and what does not hot-reload.

## 8. Where to go next

- [reference.md](reference.md): every exported function, macro and class with its lambda list and docstring.
- [from-ratatui.md](from-ratatui.md): if you know Ratatui, how its types and calls map to TUILISP.
- [api-policy.md](api-policy.md): what is public, naming conventions and the deprecation policy.
- `examples/`: `data-widgets-idiomatic.lisp` (list, table, gauge, sparkline, bar chart and calendar),
  `graphics.lisp` (canvas, world map and charts), `panels.lisp`.
