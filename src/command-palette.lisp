;;;; src/command-palette.lisp
;;;;
;;;; A window where the name of a command is typed and picked: the list narrows as it is typed.

(in-package #:tuilisp)

(defstruct (palette-state (:constructor %make-palette-state) (:copier nil))
  "What a COMMAND-PALETTE shows: the commands, the text typed and the one selected."
  (items '())
  (key #'identity)
  (input (make-input-state))
  (list (make-list-state :selected 0))
  (area nil))                           ; where the matches were last drawn

(defun make-palette-state (items &key (key #'identity))
  "A new PALETTE-STATE over ITEMS. (KEY item) is the name that is shown and matched."
  (%make-palette-state :items items :key key))

(defun palette-matches (state)
  "The commands that match what has been typed, best first."
  (fuzzy-filter (input-state-text (palette-state-input state))
                (palette-state-items state)
                :key (palette-state-key state)))

(defun palette-click (state event)
  "Choose the match that EVENT, a press of the left button, is on."
  (let ((area (palette-state-area state)))
    (when (and area
               (eq (mouse-event-kind event) :down)
               (eq (mouse-event-button event) :left)
               (rect-contains-p area (pos (mouse-event-column event) (mouse-event-row event))))
      (let* ((index (+ (list-state-offset (palette-state-list state))
                       (- (mouse-event-row event) (rect-y area))))
             (item (nth index (palette-matches state))))
        (when item
          (list-state-select (palette-state-list state) index)
          (values :choose item))))))

(defun palette-handle-event (state event)
  "Type, move or choose, as EVENT says. Up and Down (or Ctrl+P and Ctrl+N) move, PageUp and
PageDown move by a windowful, the wheel of the mouse by one. Returns (VALUES :CHOOSE item) for Enter or a click on a match,
:CANCEL for Esc, T if EVENT was used and NIL if it was not."
  (flet ((select (step)
           (let ((count (length (palette-matches state)))
                 (list (palette-state-list state)))
             (when (plusp count)
               (list-state-select list (mod (+ (or (list-state-selected list) 0) step) count))))
           t)
         (step-within (step)     ; the wheel stops at the ends
           (let ((count (length (palette-matches state)))
                 (list (palette-state-list state)))
             (when (plusp count)
               (list-state-select list (max 0 (min (1- count)
                                                   (+ (or (list-state-selected list) 0) step))))))
           t)
         (page (step)
           (let ((count (length (palette-matches state)))
                 (list (palette-state-list state))
                 (height (if (palette-state-area state)
                             (rect-height (palette-state-area state))
                             10)))
             (when (plusp count)
               (list-state-select list (max 0 (min (1- count)
                                                   (+ (or (list-state-selected list) 0)
                                                      (* step height)))))))
           t))
    (cond ((and (mouse-event-p event) (eq (mouse-event-kind event) :scroll-up)) (step-within -1))
          ((and (mouse-event-p event) (eq (mouse-event-kind event) :scroll-down)) (step-within 1))
          ((mouse-event-p event) (palette-click state event))
          ((and (key-event-p event) (eq (key-event-kind event) :release)) nil)
          ((and (key-event-p event) (key-event-matches-p event :escape)) :cancel)
          ((and (key-event-p event) (or (key-event-matches-p event :up)
                                        (key-event-matches-p event #\p :control)))
           (select -1))
          ((and (key-event-p event) (or (key-event-matches-p event :down)
                                        (key-event-matches-p event #\n :control)))
           (select 1))
          ((and (key-event-p event) (key-event-matches-p event :page-up)) (page -1))
          ((and (key-event-p event) (key-event-matches-p event :page-down)) (page 1))
          ((and (key-event-p event) (key-event-matches-p event :enter))
           (let* ((matches (palette-matches state))
                  (item (nth (or (list-state-selected (palette-state-list state)) 0) matches)))
             (if item (values :choose item) t)))
          (t (let* ((input (palette-state-input state))
                    (before (input-state-text input))
                    (used (input-handle-event input event)))
               (unless (equal before (input-state-text input))
                 (list-state-select (palette-state-list state) 0))
               used)))))

(define-widget command-palette
    ((title "Commands" :doc "The title on the border.")
     (width '(:percentage 60) :doc "The width, as a constraint.")
     (height '(:percentage 60) :doc "The height, as a constraint.")
     (highlight-style (style :add-modifier :reversed) :doc "The style of the selected command."))
  (:documentation "A centered window with a line to type in and the commands that match it, drawn
over a PALETTE-STATE.")
  (:render-stateful (area buffer state)
    (setf (palette-state-area state) nil)
    (let ((place (rect-centered area width height)))
      (unless (rect-empty-p place)
        (render (make-clear) place buffer)
        (let ((frame (bordered-block :titles (list title) :border-type :rounded)))
          (render frame place buffer)
          (let ((inner (block-inner frame place)))
            (unless (rect-empty-p inner)
              (render (make-text-input :state (palette-state-input state)
                                                :placeholder "type to search")
                               (rect (rect-x inner) (rect-y inner) (rect-width inner) 1)
                               buffer)
              (when (> (rect-height inner) 1)
                (setf (palette-state-area state)
                      (rect (rect-x inner) (1+ (rect-y inner)) (rect-width inner)
                            (1- (rect-height inner))))
                (let ((matches (palette-matches state)))
                  (if matches
                      (render-stateful
                       (make-list-widget (mapcar (palette-state-key state) matches)
                                         :highlight-style highlight-style)
                       (palette-state-area state)
                       buffer (palette-state-list state))
                      (render (paragraph "No matches" :style (style :fg :dark-gray))
                              (palette-state-area state) buffer)))))))))))

(setf (documentation 'palette-state-p 'function) "True if OBJECT is a PALETTE-STATE."
      (documentation 'palette-state-items 'function) "All the commands of a PALETTE-STATE."
      (documentation 'palette-state-key 'function) "What gives the name of a command."
      (documentation 'palette-state-input 'function) "The INPUT-STATE of what is typed."
      (documentation 'palette-state-list 'function) "The LIST-STATE of the selected match."
      (documentation 'command-palette-title 'function) "The title of a COMMAND-PALETTE."
      (documentation 'command-palette-width 'function) "The width constraint of a COMMAND-PALETTE."
      (documentation 'command-palette-height 'function) "The height constraint of a COMMAND-PALETTE."
      (documentation 'command-palette-highlight-style 'function) "The style of the selected command.")
