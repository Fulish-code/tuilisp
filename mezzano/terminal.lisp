;;;; mezzano/terminal.lisp

(in-package #:tuilisp-mezzano)

(defmacro with-mezzano-terminal ((var &key (viewport :fullscreen) (title "TUILISP")
                                        (columns 80) (rows 24) (font-size '*font-size*) events)
                                 &body body)
  "Run BODY with VAR bound to a TUILISP terminal in a new Mezzano window, as WITH-TERMINAL does
with a backend from MAKE-MEZZANO-BACKEND. TITLE, COLUMNS, ROWS and FONT-SIZE are as there and
VIEWPORT as for MAKE-TERMINAL. The window is closed however BODY is left.

EVENTS, if given, is a symbol that BODY sees bound to the event source of the window, for
POLL-EVENT and READ-EVENT. It reports keys, mouse, resizes and focus; there is no paste.
Closing the window makes the source signal EVENT-SOURCE-CLOSED."
  (let ((backend (gensym "BACKEND")))
    `(let ((,backend (make-mezzano-backend :title ,title :columns ,columns :rows ,rows
                                           :font-size ,font-size)))
       (unwind-protect
            (with-terminal (,var ,backend :viewport ,viewport)
              ,(if events
                   `(let ((,events (make-mezzano-event-source ,backend)))
                      ,@body)
                   `(progn ,@body)))
         (restore-terminal ,backend)))))
