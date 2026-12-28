# Widgets for interaction

Widgets that are not in Ratatui, for the parts an application asks its user something. Each one
is drawn like any other widget; those that react to keys keep what they need in a state object,
and a `...-handle-event` function edits it.

## Text input

```lisp
(defvar *name* (make-input-state :max-length 20))

(input-handle-event *name* message)   ; :SUBMIT on Enter, T if used, NIL if not
(render-widget frame (make-text-input :state *name* :placeholder "your name") area)
(set-cursor-position frame (+ (rect-x area) (input-cursor-column *name*)) (rect-y area))
(input-state-text *name*)
```

For a password, give `:mask #\*` to the widget, and the same character to
`input-cursor-column`. The arrows, Home, End, Ctrl+A, Ctrl+E, Ctrl+U, Ctrl+K and Ctrl+W edit
the line; Up and Down walk the history of submitted lines.

## Confirm dialog

```lisp
(setf question (make-confirm-state))   ; No is chosen at first
(confirm-handle-event question message) ; :YES, :NO, T or NIL
(render-stateful-widget frame (make-confirm :question "Delete the file?") (frame-area frame)
                        question)
```

## Command palette

```lisp
(setf palette (make-palette-state '(("Open" . :open) ("Quit" . :quit)) :key #'car))
(palette-handle-event palette message)  ; (VALUES :CHOOSE item), :CANCEL, T or NIL
(render-stateful-widget frame (make-command-palette) (frame-area frame) palette)
```

The matching is also there on its own: `(fuzzy-filter "op" items)` keeps the items that have
those letters in that order, best first.

## Modal window, spinner and key hints

```lisp
(render-widget frame (make-modal :title "Note" :text "Saved.") (frame-area frame))
(render-widget frame (make-spinner :tick ticks :label "loading") area)
(render-widget frame (make-key-hints :hints '(("Enter" "open") ("q" "quit"))) area)
```

A spinner moves when you add one to its `tick`, for instance on each tick message of the
application.

## Examples

- [`examples/sign-up.lisp`](../examples/sign-up.lisp): a form with two text inputs and a
  confirm dialog
- [`examples/launcher.lisp`](../examples/launcher.lisp): a command palette

Every name is described in the [reference](reference.md).
