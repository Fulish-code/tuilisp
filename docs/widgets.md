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

`y` and `n` answer at once; the arrows, Tab and Shift+Tab move between the two buttons, and Enter
takes the one chosen. Esc is a no. A long question is wrapped onto more lines.

## Command palette

```lisp
(setf palette (make-palette-state '(("Open" . :open) ("Quit" . :quit)) :key #'car))
(palette-handle-event palette message)  ; (VALUES :CHOOSE item), :CANCEL, T or NIL
(render-stateful-widget frame (make-command-palette) (frame-area frame) palette)
```

Up and Down, or Ctrl+P and Ctrl+N, move through the matches, PageUp and PageDown by a windowful,
and the wheel of the mouse by one.

The matching is also there on its own: `(fuzzy-filter "op" items)` keeps the items that have
those letters in that order, best first.

## Forms

```lisp
(render-widget frame (make-checkbox :label "Wrap" :checked wrap :focused t) area)
(render-widget frame (make-radio-group :items '("Red" "Blue") :selected color) area)
(radio-group-handle-event color 2 message)        ; the new index, or NIL
(render-widget frame (make-button :label "Save") area)
(button-pressed-p message)                        ; Enter or Space
(focus-handle-event field '(:name :save) message) ; the next field on Tab, or NIL
```

## Tree

```lisp
(defvar *tree* (make-tree-state (list (tree-node "src" :children (list (tree-node "a.lisp"))))))

(tree-handle-event *tree* message)   ; (VALUES :CHOOSE node) on a leaf, T or NIL
(render-stateful-widget frame (make-tree-view) area *tree*)
```

Up and Down (or `k` and `j`), PageUp, PageDown, Home and End move; Right opens a node or goes to
its first child, Left closes it or goes to its parent, and Enter or Space opens it or chooses it.

See [`examples/file-tree.lisp`](../examples/file-tree.lisp).

## Notices

```lisp
(notices-push notices "Saved." :kind :info :seconds 3)
(notices-tick notices elapsed-seconds)   ; on each tick of the application
(render-stateful-widget frame (make-notices-view) (frame-area frame) notices)
```

## The mouse

With the mouse turned on in the application, give its events to the same handlers: a click puts
the cursor in a text input, answers a confirm dialog, chooses a match of the palette and opens or
chooses a node of a tree, where the wheel also moves. They remember where they were last drawn.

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
