;;;; apps/sqlite-explorer/src/mouse.lisp
;;;;
;;;; Clicking a table, a cell or the SQL line, and turning the wheel. The places are those of the
;;;; last screen drawn.

(in-package #:tuilisp-sqlite)

(defun column-at (explorer x)
  "The index of the column of the data drawn X columns from the left of the rows, or NIL."
  (loop with left = 0
        for width in (nthcdr (explorer-first-column explorer) (explorer-widths explorer))
        for index from (explorer-first-column explorer)
        when (< x (+ left width 1)) return index
        do (incf left (1+ width))))

(defun click-object (explorer row)
  (let* ((state (explorer-list-state explorer))
         (index (+ (list-state-offset state) row)))
    (setf (explorer-focus explorer) :objects)
    (when (and (< index (length (explorer-objects explorer)))
               (not (eql index (list-state-selected state))))
      (list-state-select state index)
      (load-object explorer))))

(defun click-cell (explorer column row)
  (let* ((state (explorer-table-state explorer))
         (index (+ (table-state-offset state) row))
         (found (column-at explorer column)))
    (setf (explorer-focus explorer) :results)
    (when (< index (length (result-rows (explorer-result explorer))))
      (table-state-select state index)
      (when found
        (setf (explorer-column explorer) found)))))

(defun wheel (explorer at step)
  (flet ((over (area) (and area (rect-contains-p area at))))
    (cond ((over (explorer-objects-area explorer)) (move-object explorer step))
          ((over (explorer-content-area explorer))
           (if (eq (explorer-tab explorer) :schema)
               (scroll-schema explorer (* 3 step) 0)
               (move-row explorer (* 3 step)))))))

(defun mouse (explorer event)
  (let ((at (pos (mouse-event-column event) (mouse-event-row event))))
    (flet ((over (area) (and area (rect-contains-p area at))))
      (case (mouse-event-kind event)
        (:scroll-up (wheel explorer at -1))
        (:scroll-down (wheel explorer at 1))
        (:down
         (when (eq (mouse-event-button event) :left)
           (let ((objects (explorer-objects-area explorer))
                 (rows (explorer-rows-area explorer)))
             (cond ((over objects) (click-object explorer (- (pos-y at) (rect-y objects))))
                   ((over rows) (click-cell explorer (- (pos-x at) (rect-x rows))
                                            (- (pos-y at) (rect-y rows))))
                   ((over (explorer-query-area explorer))
                    (if (eq (explorer-focus explorer) :filter)
                        (input-handle-event (explorer-filter explorer) event)
                        (progn (setf (explorer-focus explorer) :input)
                               (input-handle-event (explorer-input explorer) event)))))))))))) 
