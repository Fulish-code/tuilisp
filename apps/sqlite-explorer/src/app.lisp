;;;; apps/sqlite-explorer/src/app.lisp
;;;;
;;;; The explorer: tables and views on the left, the data or the schema of the chosen one (or the
;;;; result of a query) on the right, a line of SQL below, a status line and a help line.

(in-package #:tuilisp-sqlite)

(defparameter *clock* #'get-internal-real-time
  "What measures how long a query takes. Rebound to make screens reproducible.")

(defparameter +max-column-width+ 40)
(defparameter +max-cell-characters+ 200)

(defun printable (string &optional (limit +max-cell-characters+))
  "STRING on one line: line breaks, tabs and other control characters are shown as symbols."
  (with-output-to-string (out)
    (loop for char across string
          for code = (char-code char)
          for count from 0
          do (when (= count limit)
               (write-char (code-char #x2026) out)
               (return))
             (write-char (code-char (case code
                                      (10 #x21B5)
                                      (9 #x2192)
                                      (t (if (or (< code 32) (<= 127 code 159)) #x00B7 code))))
                         out))))

(defun cell-text (value)
  (cond ((eq value :null) "NULL")
        (t (printable (value-text value)))))

(defun cell-line (value)
  (line (cell-text value)
        :style (cond ((eq value :null) (style :fg :dark-gray :add-modifier :italic))
                     ((consp value) (style :fg :light-cyan))
                     (t (style)))
        :alignment (if (consp value) :right :left)))

(defclass explorer ()
  ((database :initarg :database :reader explorer-database)
   (limit :initarg :limit :reader explorer-limit)
   (export-directory :initarg :export-directory :initform nil :reader explorer-export-directory
                     :documentation "Where e writes; NIL for the current directory.")
   (objects :initform '() :accessor explorer-objects)
   (list-state :initform (make-list-state) :reader explorer-list-state)
   (table-state :initform (make-table-state) :accessor explorer-table-state)
   (input :initform (make-input-state) :reader explorer-input)
   (filter :initform (make-input-state) :reader explorer-filter
           :documentation "Only the rows that hold this text are shown.")
   (focus :initform :objects :accessor explorer-focus)
   (tab :initform :data :accessor explorer-tab)
   (result :initform (make-result) :accessor explorer-result)
   (widths :initform '() :accessor explorer-widths)
   (title :initform "" :accessor explorer-title)
   (column :initform 0 :accessor explorer-column)
   (first-column :initform 0 :accessor explorer-first-column)
   (schema :initform '() :accessor explorer-schema
           :documentation "The lines of the Schema tab.")
   (schema-scroll :initform (list 0 0) :accessor explorer-schema-scroll)
   (status :initform "" :accessor explorer-status)
   (error-message :initform nil :accessor explorer-error)
   (page :initform 10 :accessor explorer-page)
   (objects-area :initform nil :accessor explorer-objects-area
                 :documentation "Where the names of the tables were last drawn.")
   (rows-area :initform nil :accessor explorer-rows-area
              :documentation "Where the rows of the data were last drawn, or NIL.")
   (content-area :initform nil :accessor explorer-content-area)
   (query-area :initform nil :accessor explorer-query-area)
   (palette :initform nil :accessor explorer-palette
            :documentation "The PALETTE-STATE of the command palette while it is open, or NIL.")
   (pending :initform nil :accessor explorer-pending
            :documentation "NIL, or (SQL . CONFIRM-STATE) of a statement that waits for a yes.")
   (detail :initform nil :accessor explorer-detail
           :documentation "The DETAIL shown over the screen, or NIL.")
   (sort :initform nil :accessor explorer-sort
         :documentation "NIL, or (COLUMN . DIRECTION) of the order of the rows.")
   (unsorted :initform '() :accessor explorer-unsorted
             :documentation "The rows in the order the database gave them.")))

;;; Loading

(defmacro reporting-errors ((explorer) &body body)
  "Run BODY, showing a database error in the status line instead of signalling it."
  `(handler-case (progn (setf (explorer-error ,explorer) nil) ,@body)
     (database-error (condition)
       (setf (explorer-error ,explorer) (database-error-message condition))
       nil)))

(defun selected-object (explorer)
  (let ((index (list-state-selected (explorer-list-state explorer))))
    (and index (nth index (explorer-objects explorer)))))

(defun show-result (explorer result title)
  (input-set-text (explorer-filter explorer) "")
  (setf (explorer-detail explorer) nil
        (explorer-sort explorer) nil
        (explorer-unsorted explorer) (result-rows result)
        (explorer-result explorer) result
        (explorer-title explorer) title
        (explorer-column explorer) 0
        (explorer-first-column explorer) 0
        (explorer-table-state explorer)
        (make-table-state :selected (and (result-rows result) 0) :selected-column 0)
        (explorer-widths explorer)
        (loop for name in (result-columns result)
              for index from 0
              collect (loop with width = (string-width (printable name))
                            for row in (result-rows result)
                            do (setf width (max width (string-width (cell-text (nth index row)))))
                            finally (return (max 1 (min width +max-column-width+)))))))

(defun timed (function)
  "The value of FUNCTION and the milliseconds it took."
  (let* ((start (funcall *clock*))
         (value (funcall function)))
    (values value (round (* 1000 (- (funcall *clock*) start)) internal-time-units-per-second))))

(defun row-count-text (result)
  (let ((count (length (result-rows result))))
    (format nil "~:[~;first ~]~D row~P" (result-truncated-p result) count count)))

(defun schema-lines (columns sql)
  (let ((width (reduce #'max columns :key (lambda (c) (string-width (printable (column-info-name c))))
                                     :initial-value 4)))
    (append
     (loop for column in columns
           collect (format nil "~A  ~A~:[~;  NOT NULL~]~:[~;  PRIMARY KEY~]~@[  DEFAULT ~A~]"
                           (pad-string (printable (column-info-name column)) width :left nil)
                           (column-info-type column)
                           (column-info-not-null-p column)
                           (plusp (column-info-primary-key column))
                           (and (not (eq (column-info-default column) :null))
                                (cell-text (column-info-default column)))))
     (list "")
     (mapcar #'printable (uiop:split-string sql :separator (list (code-char 10)))))))

(defun load-object (explorer)
  "Show the rows and the schema of the selected table or view."
  (let ((object (selected-object explorer))
        (database (explorer-database explorer)))
    (setf (explorer-schema explorer) '()
          (explorer-schema-scroll explorer) (list 0 0))
    (show-result explorer (make-result) (if object (printable (car object)) ""))
    (when object
      (reporting-errors (explorer)
        (multiple-value-bind (columns sql) (db-schema database (car object))
          (setf (explorer-schema explorer) (schema-lines columns sql)))
        (multiple-value-bind (result time)
            (timed (lambda () (db-rows database (car object) (explorer-limit explorer))))
          (show-result explorer result (printable (car object)))
          (let ((total (if (result-truncated-p result)
                           (db-row-count database (car object))
                           nil)))
            (setf (explorer-status explorer)
                  (format nil "~A~@[ of ~D~] in ~D ms" (row-count-text result) total time))))))))

(defun reload-objects (explorer)
  "Read the list of tables and views again, keeping the selection where it can."
  (reporting-errors (explorer)
    (setf (explorer-objects explorer) (db-objects (explorer-database explorer))))
  (let ((state (explorer-list-state explorer))
        (count (length (explorer-objects explorer))))
    (list-state-select state (and (plusp count)
                                  (min (or (list-state-selected state) 0) (1- count))))))

(defun make-explorer (database &key (limit 500) export-directory)
  "The state of the application for DATABASE, showing at most LIMIT rows of any result. Results
are exported to EXPORT-DIRECTORY, the current directory if it is NIL."
  (let ((explorer (make-instance 'explorer :database database :limit limit
                                           :export-directory export-directory)))
    (reload-objects explorer)
    (unless (explorer-error explorer)
      (load-object explorer))
    explorer))

(defun run-query (explorer sql)
  (when (plusp (length (string-trim " " sql)))
    (reporting-errors (explorer)
      (multiple-value-bind (result time)
          (timed (lambda () (db-query (explorer-database explorer) sql (explorer-limit explorer))))
        (setf (explorer-tab explorer) :data)
        (show-result explorer result "Query result")
        (setf (explorer-status explorer)
              (format nil "~A in ~D ms" (row-count-text result) time))
        ;; A statement that writes may have made or dropped tables.
        (unless (database-read-only-p (explorer-database explorer))
          (reload-objects explorer))))))

;;; Keys

(defun next-focus (focus step)
  (let ((ring '(:objects :results :input)))
    (nth (mod (+ (position focus ring) step) 3) ring)))

(defun move-object (explorer step)
  (let* ((state (explorer-list-state explorer))
         (count (length (explorer-objects explorer)))
         (old (list-state-selected state)))
    (when old
      (let ((new (max 0 (min (1- count) (+ old step)))))
        (unless (= new old)
          (list-state-select state new)
          (load-object explorer))))))

(defun move-row (explorer step)
  (let* ((state (explorer-table-state explorer))
         (count (length (result-rows (explorer-result explorer)))))
    (when (plusp count)
      (table-state-select state (max 0 (min (1- count)
                                            (+ (or (table-state-selected state) 0) step)))))))

(defun move-column (explorer step)
  (let ((count (length (result-columns (explorer-result explorer)))))
    (when (plusp count)
      (setf (explorer-column explorer)
            (max 0 (min (1- count) (+ (explorer-column explorer) step)))))))

(defun scroll-schema (explorer lines columns)
  (destructuring-bind (y x) (explorer-schema-scroll explorer)
    (setf (explorer-schema-scroll explorer)
          (list (max 0 (min (1- (max 1 (length (explorer-schema explorer)))) (+ y lines)))
                (max 0 (min 1000 (+ x columns)))))))

(defun browse-key (explorer message)
  "The keys that work when the SQL line does not have the focus."
  (let ((schema (eq (explorer-tab explorer) :schema))
        (page (explorer-page explorer)))
    (key-case message
      (#\q :quit)
      ((#\1 #\d) (setf (explorer-tab explorer) :data))
      ((#\2 #\s) (setf (explorer-tab explorer) :schema))
      (#\r (reload-objects explorer) (load-object explorer))
      (#\: (setf (explorer-focus explorer) :input))
      (#\? (open-help explorer))
      (#\/ (when (and (not schema) (result-columns (explorer-result explorer)))
             (setf (explorer-focus explorer) :filter)))
      (t (if (eq (explorer-focus explorer) :objects)
             (key-case message
               ((:up #\k) (move-object explorer -1))
               ((:down #\j) (move-object explorer 1))
               (:home (move-object explorer (- (length (explorer-objects explorer)))))
               (:end (move-object explorer (length (explorer-objects explorer))))
               (:enter (setf (explorer-focus explorer) :results)))
             (key-case message
               ((:up #\k) (if schema (scroll-schema explorer -1 0) (move-row explorer -1)))
               ((:down #\j) (if schema (scroll-schema explorer 1 0) (move-row explorer 1)))
               ((:left #\h) (if schema (scroll-schema explorer 0 -4) (move-column explorer -1)))
               ((:right #\l) (if schema (scroll-schema explorer 0 4) (move-column explorer 1)))
               (:page-up (if schema (scroll-schema explorer (- page) 0) (move-row explorer (- page))))
               (:page-down (if schema (scroll-schema explorer page 0) (move-row explorer page)))
               (:home (move-row explorer (- (length (result-rows (explorer-result explorer))))))
               (:end (move-row explorer (length (result-rows (explorer-result explorer)))))
               (:enter (unless schema (open-cell explorer)))
               (#\0 (unless schema (move-column explorer (- (length (result-columns (explorer-result explorer)))))))
               (#\$ (unless schema (move-column explorer (length (result-columns (explorer-result explorer))))))
               (#\v (unless schema (open-row explorer)))
               (#\o (unless schema (sort-by-column explorer)))
               (#\e (unless schema (export-result explorer)))
               (#\E (unless schema (export-result explorer "json")))
               (:escape (setf (explorer-focus explorer) :objects))))))))

(defmethod app-update ((explorer explorer) message)
  (cond ((explorer-pending explorer)
         (confirm-key explorer message)
         nil)
        ((explorer-palette explorer)
         (palette-key explorer message))
        ((key-event-matches-p message #\p :control)
         (open-palette explorer)
         nil)
        ((explorer-detail explorer)
         (when (key-event-p message)
           (detail-key explorer message))
         nil)
        ((mouse-event-p message)
         (mouse explorer message)
         nil)
        ((eq (explorer-focus explorer) :filter)
         (let ((filter (explorer-filter explorer))
               (before (input-state-text (explorer-filter explorer))))
           (cond ((key-event-matches-p message :escape)
                  (input-set-text filter "")
                  (setf (explorer-focus explorer) :results))
                 ((eq (input-handle-event filter message) :submit)
                  (setf (explorer-focus explorer) :results)))
           (unless (string= before (input-state-text filter))
             (filter-rows explorer)))
         nil)
        ((key-event-matches-p message :tab)
         (setf (explorer-focus explorer) (next-focus (explorer-focus explorer) 1))
         nil)
        ((or (key-event-matches-p message :backtab)
             (key-event-matches-p message :backtab :shift))
         (setf (explorer-focus explorer) (next-focus (explorer-focus explorer) -1))
         nil)
        ((eq (explorer-focus explorer) :input)
         (cond ((key-event-matches-p message :escape)
                (setf (explorer-focus explorer) :results))
               ((eq (input-handle-event (explorer-input explorer) message) :submit)
                (submit-query explorer (input-state-text (explorer-input explorer)))))
         nil)
        ((key-event-p message)
         (if (eq (browse-key explorer message) :quit) :quit nil))))

(defmethod app-minimum-size ((explorer explorer))
  '(60 14))

;;; Drawing

(defun panel (title focused)
  (bordered-block :titles (list title)
                  :border-type (if focused :thick :rounded)
                  :border-style (if focused (style :fg :yellow) (style :fg :dark-gray))))

(defun draw-objects (explorer frame area)
  (setf (explorer-objects-area explorer) (block-inner (panel "Tables" nil) area))
  (render-stateful-widget
   frame
   (make-list-widget
    (loop for (name . kind) in (explorer-objects explorer)
          collect (if (eq kind :view)
                      (line (format nil "~A (view)" (printable name)) :style (style :fg :light-magenta))
                      (line (printable name))))
    :block (panel "Tables" (eq (explorer-focus explorer) :objects))
    :highlight-style (style :fg :black :bg :cyan))
   area
   (explorer-list-state explorer)))

(defun visible-columns (explorer width)
  "The widths of the columns to draw in WIDTH columns, starting at the first one that keeps the
selected column in view."
  (let* ((widths (explorer-widths explorer))
         (column (explorer-column explorer))
         (first (min (explorer-first-column explorer) column)))
    (loop while (and (< first column)
                     (> (+ (reduce #'+ (subseq widths first (1+ column))) (- column first)) width))
          do (incf first))
    (setf (explorer-first-column explorer) first)
    (loop with used = 0
          for w in (nthcdr first widths)
          while (< used width)
          collect (min w (- width used))
          do (incf used (1+ w)))))

(defun draw-data (explorer frame area block)
  (let* ((result (explorer-result explorer))
         (inner-width (max 0 (- (rect-width area) 2))))
    (setf (explorer-page explorer) (max 1 (- (rect-height area) 3)))
    (if (null (result-columns result))
        (render-widget frame
                       (paragraph (if (explorer-error explorer) "" "No rows.")
                                  :block block :style (style :fg :dark-gray))
                       area)
        (let* ((widths (visible-columns explorer inner-width))
               (first (explorer-first-column explorer))
               (count (length widths))
               (state (explorer-table-state explorer)))
          (table-state-select-column state (- (explorer-column explorer) first))
          ;; the first line inside the border is the header
          (let ((inside (block-inner block area)))
            (setf (explorer-rows-area explorer)
                  (rect (rect-x inside) (1+ (rect-y inside)) (rect-width inside)
                        (max 0 (1- (rect-height inside))))))
          (flet ((slice (list) (subseq list first (+ first count))))
            (render-stateful-widget
             frame
             (make-table (mapcar (lambda (row) (mapcar #'cell-line (slice row))) (result-rows result))
                         widths
                         :header (make-table-row (slice (header-names explorer))
                                            :style (style :fg :yellow :add-modifier :bold))
                         :block block
                         :row-highlight-style (style :bg :dark-gray)
                         :cell-highlight-style (style :add-modifier :reversed))
             area
             state))))))

(defun draw-content (explorer frame area)
  (let* ((schema (eq (explorer-tab explorer) :schema))
         (filter (input-state-text (explorer-filter explorer)))
         (block (panel (format nil "~A~:[~; (schema)~]~@[ (filter: ~A)~]" (explorer-title explorer)
                               schema (and (not schema) (string/= filter "") (printable filter)))
                       (eq (explorer-focus explorer) :results))))
    (setf (explorer-content-area explorer) area
          (explorer-rows-area explorer) nil)
    (if (eq (explorer-tab explorer) :schema)
        (progn
          (setf (explorer-page explorer) (max 1 (- (rect-height area) 2)))
          (render-widget frame
                         (paragraph (text (mapcar #'line (explorer-schema explorer)))
                                    :block block :scroll (explorer-schema-scroll explorer))
                         area))
        (draw-data explorer frame area block))))

(defun status-line (explorer)
  (if (explorer-error explorer)
      (line (format nil "Error: ~A" (printable (explorer-error explorer) 500))
            :style (style :fg :light-red :add-modifier :bold))
      (let* ((result (explorer-result explorer))
             (row (table-state-selected (explorer-table-state explorer)))
             (name (nth (explorer-column explorer) (result-columns result))))
        (line (format nil "~A~@[  |  ~A~]" (explorer-status explorer)
                      (and (eq (explorer-focus explorer) :results)
                           (eq (explorer-tab explorer) :data)
                           row name
                           (format nil "col ~D/~D  row ~D, ~A = ~A" (1+ (explorer-column explorer))
                                   (length (result-columns result)) (1+ row) (printable name)
                                   (cell-text (nth (explorer-column explorer)
                                                   (nth row (result-rows result)))))))
              :style (style :fg :light-green)))))

(defun help-hints (explorer)
  (case (explorer-focus explorer)
    (:objects '(("Ctrl+P" "commands") ("Tab" "focus") ("up/down" "table") ("Enter" "open") ("?" "keys") ("1" "data")
                ("2" "schema") ("r" "reload") ("q" "quit")))
    (:results '(("Tab" "focus") ("arrows" "move") ("/" "filter") ("Enter" "cell") ("v" "row")
                ("?" "keys") ("q" "quit")))
    (:filter '(("Enter" "keeps the filter") ("Esc" "clears it")))
    (t '(("Enter" "run") ("up/down" "history") ("Ctrl+U/W" "erase") ("Tab" "focus") ("Esc" "leave")))))

(defmethod app-view ((explorer explorer) frame)
  (let ((database (explorer-database explorer)))
    (with-layout (:vertical 1 (:fill 1) 3 1 1 :in frame) (head body query status help)
      (render-widget frame
                     (line (list (span " SQLite explorer " (style :fg :black :bg :cyan :add-modifier :bold))
                                 (span (format nil " ~A " (printable (file-namestring (database-name database))))
                                       (style :add-modifier :bold))
                                 (if (database-read-only-p database)
                                     (span "read-only" (style :fg :green))
                                     (span "WRITABLE" (style :fg :light-red :add-modifier :bold)))))
                     head)
      (with-layout (:horizontal (max 16 (min 30 (floor (rect-width body) 4))) (:fill 1) :in body)
          (left right)
        (draw-objects explorer frame left)
        (draw-content explorer frame right))
      (let* ((filtering (eq (explorer-focus explorer) :filter))
             (focused (or filtering (eq (explorer-focus explorer) :input)))
             (block (panel (if filtering "Filter" "SQL") focused))
             (inner (block-inner block query))
             (state (if filtering (explorer-filter explorer) (explorer-input explorer))))
        (render-widget frame block query)
        (setf (explorer-query-area explorer) query)
        (render-widget frame (make-text-input :state state
                                              :placeholder (if filtering
                                                               "text to look for"
                                                               ": then a statement, Enter runs it"))
                       inner)
        (when (and focused (not (rect-empty-p inner)))
          (set-cursor-position frame (+ (rect-x inner) (input-cursor-column state)) (rect-y inner))))
      (render-widget frame (status-line explorer) status)
      (render-widget frame (make-key-hints :hints (help-hints explorer)) help))
    (when (explorer-detail explorer)
      (draw-detail explorer frame (frame-area frame)))
    (when (explorer-palette explorer)
      (render-stateful-widget frame (make-command-palette) (frame-area frame)
                              (explorer-palette explorer)))
    (when (explorer-pending explorer)
      (draw-confirm explorer frame))))
