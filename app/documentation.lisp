;;;; app/documentation.lisp
;;;;
;;;; Documentation strings of the exported readers and accessors of APP and APP-FAILURE.

(in-package #:tuilisp-app)

(defmacro document-functions (&body entries)
  "Set the documentation of each function named in ENTRIES, a list of (NAME DOCSTRING)."
  `(progn ,@(loop for (name doc) in entries
                  collect `(setf (documentation ',name 'function) ,doc))
           nil))

(document-functions
  (app-backend
   "The backend that APP draws on, or NIL when it uses the real console.")
  (app-error-policy
   "What the loop does when the update or view of APP signals an error: :PANEL, :SKIP or :DEBUGGER. You can set it.")
  (app-failure-condition
   "Return the condition of an APP-FAILURE. It can be set with SETF.")
  (app-failure-condition "The error that FAILURE caught.")
  (app-failure-count
   "Return the count of an APP-FAILURE. It can be set with SETF.")
  (app-failure-count "How many times in a row the same thing failed.")
  (app-failure-description
   "Return the description of an APP-FAILURE. It can be set with SETF.")
  (app-failure-description
   "What was being done when FAILURE happened; for an :UPDATE failure, the message.")
  (app-failure-kind
   "Return the kind of an APP-FAILURE. It can be set with SETF.")
  (app-failure-kind
   "What failed: :UPDATE, :VIEW, :WIDGET, :SUBSCRIPTIONS, :FRAME or :LOOP.")
  (app-failure-p "True if OBJECT is an APP-FAILURE.")
  (app-failure-p "True if OBJECT is an APP-FAILURE.")
  (app-failure-time
   "Return the time of an APP-FAILURE. It can be set with SETF.")
  (app-failure-time "The time at which FAILURE was caught.")
  (app-frame-count "The number of frames that the loop of APP has drawn.")
  (app-lock
   "The recursive lock that the loop of APP holds while it updates the state and draws; see WITH-APP-STATE.")
  (app-name "The name of APP, which is the name of its state class.")
  (app-p "True if OBJECT is an APP.")
  (app-poll-interval
   "The longest the loop of APP waits for input, in seconds, before it looks at the other things it has to do.")
  (app-refresh-interval
   "The seconds between frames of APP when nothing changes, or NIL to draw only when something changed. You can set it.")
  (app-status
   "The status of APP: :CREATED, :STARTING, :RUNNING, :STOPPING, :STOPPED or :FAILED.")
  (app-terminal
   "The terminal that APP draws on while it runs, otherwise NIL.")
  (app-thread "The thread that runs the loop of APP, or NIL.")
  (app-too-small-policy
   "What the loop of APP does when the terminal is too small: :WAIT, :CLIP or :ERROR. You can set it.")
  (app-update-function
   "The function that overrides the UPDATE method of the state of APP, or NIL.")
  (app-view-function
   "The function that overrides the VIEW method of the state of APP, or NIL.")
  (app-widget-error-policy
   "What the loop of APP does when a widget signals an error while rendering: :PLACEHOLDER, :SKIP or :ERROR. You can set it.")
)
