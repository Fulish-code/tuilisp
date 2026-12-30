;;;; src/text-input.lisp
;;;;
;;;; A one-line text input: its state, the keys that edit it, a history, and the widget that draws
;;;; it.
;;;;
;;;; The cursor and the scroll count grapheme clusters, not characters or columns: a wide or a
;;;; combined character is one step, and is never cut in half at either edge.

(in-package #:tuilisp)

(defstruct (input-state (:constructor %make-input-state))
  "What a TEXT-INPUT edits: the text, the cursor, the scroll and the history of submitted lines."
  (graphemes '())                       ; the text, as a list of grapheme clusters
  (cursor 0)                            ; graphemes before the cursor
  (scroll 0)                            ; graphemes hidden on the left
  (history '())                         ; submitted lines, newest first
  (history-index nil)                   ; which history entry is shown, or NIL for the draft
  (draft "")
  (max-length nil)                      ; the most graphemes the text may have, or NIL
  (area nil))                           ; where it was last drawn

(defun input-state-text (state)
  (format nil "~{~A~}" (input-state-graphemes state)))

(defun input-clean-text (text)
  "TEXT with line breaks and tabs made into spaces and the other control characters removed."
  (let ((crlf (coerce (list (code-char 13) (code-char 10)) 'string)))
    (loop for found = (search crlf text)
          while found
          do (setf text (concatenate 'string (subseq text 0 found) " " (subseq text (+ found 2))))))
  (with-output-to-string (out)
    (loop for char across text
          for code = (char-code char)
          do (cond ((member code '(9 10 13)) (write-char #\Space out))
                   ((or (< code 32) (<= 127 code 159)))
                   (t (write-char char out))))))

(defun input-set-text (state text)
  "Replace the text of STATE, leaving the cursor at its end."
  (let ((graphemes (string-graphemes (input-clean-text text)))
        (limit (input-state-max-length state)))
    (setf (input-state-graphemes state)
          (if (and limit (> (length graphemes) limit)) (subseq graphemes 0 limit) graphemes)))
  (setf (input-state-cursor state) (length (input-state-graphemes state))
        (input-state-scroll state) 0)
  state)

(defun make-input-state (&key (text "") history max-length)
  "A new INPUT-STATE holding TEXT, with the cursor at its end. HISTORY is a list of earlier lines,
newest first. MAX-LENGTH, if given, is the most graphemes the text may have: what would go past it
is not typed."
  (input-set-text (%make-input-state :history history :max-length max-length) text))

(defun input-replace (state start end text)
  "Put TEXT in place of the graphemes from START to END and leave the cursor after it."
  (let* ((graphemes (input-state-graphemes state))
         (before (format nil "~{~A~}~A" (subseq graphemes 0 start) text))
         (after (format nil "~{~A~}" (nthcdr end graphemes))))
    ;; The inserted text may join its neighbours into one cluster, so segment again.
    (setf (input-state-graphemes state) (string-graphemes (concatenate 'string before after))
          (input-state-cursor state) (min (length (string-graphemes before))
                                          (length (input-state-graphemes state)))))
  state)

(defun input-insert (state text)
  "Insert TEXT at the cursor."
  (let* ((cursor (input-state-cursor state))
         (limit (input-state-max-length state))
         (added (string-graphemes (input-clean-text text)))
         (room (and limit (max 0 (- limit (length (input-state-graphemes state)))))))
    (if (and room (> (length added) room))
        (setf added (subseq added 0 room)))
    (input-replace state cursor cursor (format nil "~{~A~}" added))))

(defun input-word-boundary (state direction)
  "Where the cursor goes when it moves a word to the left (-1) or to the right (1)."
  (let ((graphemes (coerce (input-state-graphemes state) 'vector))
        (position (input-state-cursor state)))
    (flet ((space-p (index) (string= (svref graphemes index) " ")))
      (if (minusp direction)
          (progn
            (loop while (and (plusp position) (space-p (1- position))) do (decf position))
            (loop while (and (plusp position) (not (space-p (1- position)))) do (decf position)))
          (progn
            (loop while (and (< position (length graphemes)) (space-p position)) do (incf position))
            (loop while (and (< position (length graphemes)) (not (space-p position)))
                  do (incf position)))))
    position))

(defun input-history-move (state step)
  "Show the entry STEP older (or newer, if negative) than the one shown."
  (let* ((history (input-state-history state))
         (index (+ (or (input-state-history-index state) -1) step)))
    (cond ((or (< index -1) (>= index (length history))))
          (t (when (null (input-state-history-index state))
               (setf (input-state-draft state) (input-state-text state)))
             (input-set-text state (if (= index -1) (input-state-draft state) (nth index history)))
             (setf (input-state-history-index state) (if (= index -1) nil index))))))

(defun input-submit (state)
  "Remember the text in the history and return it."
  (let ((text (input-state-text state)))
    (when (and (plusp (length (string-trim " " text)))
               (not (equal text (first (input-state-history state)))))
      (push text (input-state-history state)))
    (setf (input-state-history-index state) nil)
    text))

(defun input-column-position (state column)
  "The number of graphemes before the one drawn at COLUMN of the area."
  (let ((position (input-state-scroll state))
        (x 0))
    (dolist (grapheme (nthcdr position (input-state-graphemes state)) position)
      (incf x (string-cell-width grapheme))
      (when (> x column)
        (return position))
      (incf position))))

(defun input-click (state event)
  "Move the cursor to where EVENT, a press of the left button, is. True if it is on the input."
  (let ((area (input-state-area state)))
    (when (and area
               (eq (mouse-event-kind event) :down)
               (eq (mouse-event-button event) :left)
               (rect-contains-p area (pos (mouse-event-column event) (mouse-event-row event))))
      (setf (input-state-cursor state)
            (input-column-position state (- (mouse-event-column event) (rect-x area))))
      t)))

(defun input-handle-event (state event)
  "Edit STATE as EVENT, a key, a paste or a click where it was last drawn, says. Returns :SUBMIT for Enter (the line is then in the
history), T if the event was used and NIL if it was not."
  (cond ((paste-event-p event) (input-insert state (paste-event-text event)) t)
        ((mouse-event-p event) (input-click state event))
        ((or (not (key-event-p event)) (eq (key-event-kind event) :release)) nil)
        (t (let ((code (key-event-code event))
                 (cursor (input-state-cursor state))
                 (end (length (input-state-graphemes state))))
             (flet ((move (position)
                      (setf (input-state-cursor state) (max 0 (min end position)))
                      t)
                    (erase (start stop)
                      (input-replace state start stop "")
                      t))
               (cond ((key-event-matches-p event :enter) (input-submit state) :submit)
                     ((key-event-matches-p event :left :control) (move (input-word-boundary state -1)))
                     ((key-event-matches-p event :right :control) (move (input-word-boundary state 1)))
                     ((key-event-matches-p event :left) (move (1- cursor)))
                     ((key-event-matches-p event :right) (move (1+ cursor)))
                     ((or (key-event-matches-p event :home)
                          (key-event-matches-p event #\a :control))
                      (move 0))
                     ((or (key-event-matches-p event :end)
                          (key-event-matches-p event #\e :control))
                      (move end))
                     ((key-event-matches-p event :backspace) (erase (max 0 (1- cursor)) cursor))
                     ((key-event-matches-p event :delete) (erase cursor (min end (1+ cursor))))
                     ((key-event-matches-p event #\u :control) (erase 0 cursor))
                     ((key-event-matches-p event #\k :control) (erase cursor end))
                     ((key-event-matches-p event #\w :control)
                      (erase (input-word-boundary state -1) cursor))
                     ((key-event-matches-p event :up) (input-history-move state 1) t)
                     ((key-event-matches-p event :down) (input-history-move state -1) t)
                     ((and (characterp code)
                           (not (intersection (key-modifier-names (key-event-modifiers event))
                                              '(:control :alt))))
                      (input-insert state (string code))
                      t)
                     (t nil)))))))

;;; Drawing

(defun input-graphemes-width (graphemes)
  (loop for grapheme in graphemes sum (string-cell-width grapheme)))

(defun input-shown-graphemes (state mask)
  "What is drawn for the text of STATE: its graphemes, or MASK once for each of them."
  (if mask
      (make-list (length (input-state-graphemes state)) :initial-element (string mask))
      (input-state-graphemes state)))

(defun input-first-fitting (widths end room)
  "The leftmost index from which the WIDTHS up to END add up to ROOM columns at most."
  (let ((start end)
        (used 0))
    (loop while (plusp start)
          do (incf used (svref widths (1- start)))
             (when (> used room) (return))
             (decf start))
    start))

(defun input-fit-scroll (state width mask)
  "Move the scroll of STATE so that the cursor is within WIDTH columns, and no further left than
the text needs. It takes time in proportion to the length of the text."
  (let* ((widths (map 'simple-vector #'string-cell-width (input-shown-graphemes state mask)))
         (cursor (input-state-cursor state))
         ;; one column is kept for the cursor itself
         (room (max 0 (1- width))))
    (setf (input-state-scroll state)
          (min (max (min (input-state-scroll state) cursor)
                    (input-first-fitting widths cursor room))
               (input-first-fitting widths (length widths) room)))))

(define-widget text-input
    ((state nil :doc "The INPUT-STATE shown and scrolled.")
     (style (style) :doc "The style of the text.")
     (placeholder "" :doc "Shown while there is no text.")
     (placeholder-style (style :fg :dark-gray) :doc "The style of the placeholder.")
     (mask nil :doc "NIL, or a character shown in place of each grapheme, for a password."))
  (:documentation "One line of editable text. Draw it over the state that INPUT-HANDLE-EVENT edits, then
put the terminal cursor at INPUT-CURSOR-COLUMN.")
  (:render (area buffer)
    (setf (input-state-area state) area)
    (unless (rect-empty-p area)
      (input-fit-scroll state (rect-width area) mask)
      (if (input-state-graphemes state)
          (buffer-set-stringn buffer (rect-x area) (rect-y area)
                              ;; only the graphemes that may be seen are put together
                              (format nil "~{~A~}"
                                      (loop with used = 0
                                            for grapheme in (nthcdr (input-state-scroll state)
                                                                    (input-shown-graphemes state mask))
                                            while (< used (rect-width area))
                                            collect grapheme
                                            do (incf used (string-cell-width grapheme))))
                              (rect-width area) style)
          (buffer-set-stringn buffer (rect-x area) (rect-y area) placeholder
                              (rect-width area) placeholder-style)))))

(defun input-cursor-column (state &optional mask)
  "The column of the cursor inside the area where STATE was last drawn. Give the MASK of the
TEXT-INPUT, if it has one."
  (input-graphemes-width (subseq (input-shown-graphemes state mask)
                           (input-state-scroll state) (input-state-cursor state))))

(setf (documentation 'input-state-p 'function) "True if OBJECT is an INPUT-STATE."
      (documentation 'input-state-cursor 'function) "The number of graphemes before the cursor."
      (documentation 'input-state-scroll 'function) "The number of graphemes hidden on the left."
      (documentation 'input-state-history 'function) "The submitted lines, newest first.")

(setf (documentation 'input-state-text 'function) "The text of STATE, as a string."
      (documentation 'text-input-state 'function) "The INPUT-STATE of a TEXT-INPUT."
      (documentation 'text-input-style 'function) "The style of a TEXT-INPUT.")
(setf (documentation 'text-input-placeholder 'function) "What a TEXT-INPUT shows while it is empty."
      (documentation 'text-input-placeholder-style 'function) "The style of that placeholder.")
(setf (documentation 'text-input-mask 'function) "The character that hides the text of a TEXT-INPUT, or NIL.")
(setf (documentation 'input-state-max-length 'function) "The most graphemes the text of STATE may have, or NIL.")
