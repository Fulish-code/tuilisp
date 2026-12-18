;;;; examples/gallery/table.lisp
;;;;
;;;; Port of Ratatui's examples/apps/table: a table of people with four-line rows, a selected row,
;;;; column and cell, a scrollbar and a footer. Up/down (j/k) move the row, left/right (h/l) the
;;;; column, Shift+left/right (H/L) change the color palette, q or Escape quits.
;;;;
;;;; What differs: the 20 people are a fixed list instead of fake data, sorted by name; the
;;;; palette is a variable looked up on every frame, so the colors come from TAILWIND and a style
;;;; defined with DEFINE-STYLE can be changed from the REPL. The fourth person has one cell that
;;;; spans two columns, as in the original.
;;;;
;;;;   sbcl --load ~/quicklisp/setup.lisp --eval '(push #p"/path/to/tuilisp/" asdf:*central-registry*)' \
;;;;        --eval '(ql:quickload "tuilisp-app")' --load examples/gallery/table.lisp \
;;;;        --eval '(tuilisp-gallery-table:main)' --eval '(quit)'

(defpackage #:tuilisp-gallery-table
  (:use #:cl #:tuilisp)
  (:export #:main #:people-table))

(in-package #:tuilisp-gallery-table)

(defparameter *palettes* '(:blue :emerald :indigo :red))
(defparameter *item-height* 4)

(defparameter *info-text*
  '("(Esc) quit | (Up) move up | (Down) move down | (Left) move left | (Right) move right"
    "(Shift + Right) next color | (Shift + Left) previous color"))

(defparameter *people*
  (sort (loop for (name street town email)
                in '(("Ada Lovelace" "12 Byron Road" "London, UK 10001" "ada@analytical.example")
                     ("Alan Turing" "1 Bletchley Park" "Milton Keynes, UK 20002" "alan@enigma.example")
                     ("Barbara Liskov" "7 Substitution Way" "Cambridge, MA 02139" "barbara@clu.example")
                     ("Claude Shannon" "3 Entropy Lane" "Ann Arbor, MI 48104" "claude@bits.example")
                     ("Dennis Ritchie" "11 Pipe Street" "Murray Hill, NJ 07974" "dmr@unix.example")
                     ("Donald Knuth" "4 Literate Avenue" "Stanford, CA 94305" "don@taocp.example")
                     ("Edsger Dijkstra" "9 Semaphore Court" "Austin, TX 78712" "ewd@goto.example")
                     ("Frances Allen" "5 Optimizer Row" "Yorktown, NY 10598" "fran@compilers.example")
                     ("Grace Hopper" "8 Compiler Close" "Arlington, VA 22201" "grace@cobol.example")
                     ("Guy Steele" "6 Scheme Terrace" "Cambridge, MA 02142" "guy@lambda.example")
                     ("John McCarthy" "2 Cons Cell Drive" "Stanford, CA 94305" "jmc@lisp.example")
                     ("Kathleen Booth" "10 Assembly Walk" "Birkbeck, UK 30003" "kathleen@arc.example")
                     ("Ken Thompson" "13 Regex Place" "Murray Hill, NJ 07974" "ken@bell.example")
                     ("Leslie Lamport" "14 Clock Circle" "Mountain View, CA 94043" "leslie@paxos.example")
                     ("Margaret Hamilton" "15 Apollo Drive" "Cambridge, MA 02139" "margaret@apollo.example")
                     ("Niklaus Wirth" "16 Pascal Pass" "Zurich, CH 8092" "niklaus@modula.example")
                     ("Radia Perlman" "17 Spanning Tree" "Redmond, WA 98052" "radia@routing.example")
                     ("Rob Pike" "18 Goroutine Gate" "Mountain View, CA 94043" "rob@plan9.example")
                     ("Sophie Wilson" "19 Arm Alley" "Cambridge, UK 40004" "sophie@risc.example")
                     ("Tim Berners-Lee" "20 Hypertext Hill" "Geneva, CH 1211" "tim@web.example"))
              collect (list name (format nil "~A~%~A" street town) email))
        #'string< :key #'first))

(defun lines-of (string)
  (loop with start = 0
        for end = (position #\Newline string :start start)
        collect (subseq string start end)
        while end do (setf start (1+ end))))

(defun longest-line (strings)
  "The width of the widest line of any of STRINGS, which may have several lines."
  (loop for string in strings
        maximize (loop for part in (lines-of string) maximize (string-width part))))

(define-widget footer ((color :blue) (lines *info-text*))
  (:render (area buffer)
    (render (paragraph lines
                       :alignment :center
                       :style (compose-style (tailwind :slate 200) :on (tailwind :slate 950))
                       :block (bordered-block :border-type :double
                                              :border-style (compose-style (tailwind color 400))))
            area buffer)))

(define-app people-table
    ((table-state (make-table-state :selected 0))
     (scroll-state (make-scrollbar-state (* (1- (length *people*)) *item-height*)))
     (color-index 0))
  (:minimum-size 40 10)
  (:update (state message)
    (flet ((select-row (index)
             (table-state-select table-state index)
             (setf (scrollbar-state-position scroll-state) (* index *item-height*)))
           (shift (delta)
             (setf color-index (mod (+ color-index delta) (length *palettes*)))))
      (let ((row (or (table-state-selected table-state) 0))
            (count (length *people*)))
        (key-case message
          ((#\q :escape) :quit)
          ((#\j :down) (select-row (mod (1+ row) count)))
          ((#\k :up) (select-row (mod (1- row) count)))
          (((:shift :right) #\L) (shift 1))
          (((:shift :left) #\H) (shift -1))
          ((#\l :right) (table-state-select-next-column table-state))
          ((#\h :left) (table-state-select-previous-column table-state))))))
  (:view (state frame)
    (let* ((color (nth color-index *palettes*))
           (slate (tailwind :slate 200)))
      (with-styles ((header slate :on (tailwind color 900))
                    (row-style :reversed (tailwind color 400))
                    (column-style (tailwind color 400))
                    (cell-style :reversed (tailwind color 600)))
        (with-layout (:vertical (:min 5) 4 :in frame) (body bottom)
          (render-stateful-widget
           frame
           (make-table
            (loop for (name address email) in *people*
                  for i from 0
                  collect (make-table-row
                           (list (format nil "~%~A~%" name)
                                 (if (= i 3)
                                     (make-table-cell (format nil "~%[no address or email address is available for this person]~%")
                                                      :column-span 2)
                                     (format nil "~%~A~%" address))
                                 (format nil "~%~A~%" email))
                           :height *item-height*
                           :style (compose-style slate :on (tailwind :slate (if (evenp i) 950 900)))))
            (list (1+ (longest-line (mapcar #'first *people*)))
                  (list :min (1+ (longest-line (mapcar #'second *people*))))
                  (list :min (longest-line (mapcar #'third *people*))))
            :header (make-table-row '("Name" "Address" "Email") :style header)
            :row-highlight-style row-style
            :column-highlight-style column-style
            :cell-highlight-style cell-style
            :highlight-symbol (list "" " █ " " █ " "")
            :highlight-spacing :always
            :style (compose-style :on (tailwind :slate 950)))
           body table-state)
          (render-stateful-widget frame (make-scrollbar :vertical-right :begin-symbol nil :end-symbol nil)
                                  (rect-inner body (margin 1 1)) scroll-state)
          (render-widget frame (make-footer :color color) bottom))))))

(defun main ()
  "Run the table example on the terminal."
  (tuilisp-app:run-app 'people-table))
