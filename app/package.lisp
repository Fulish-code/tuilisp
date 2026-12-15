;;;; app/package.lisp

(defpackage #:tuilisp-app
  (:use #:cl #:tuilisp)
  (:documentation "Runs TUILISP applications (see DEFINE-APP) in a thread of their own, so that
the REPL stays free: hot reloading, a message queue and inspection. It needs threads, which the
core does not: it supports the implementations that Bordeaux-Threads supports with threads.")
  (:export
   ;; the running application
   #:app #:app-p #:app-name #:app-state #:app-thread #:app-status #:app-running-p
   #:app-frame-count #:app-terminal #:app-backend #:app-lock
   #:app-view-function #:app-update-function #:app-refresh-interval #:app-poll-interval
   #:app-too-small-policy #:app-widget-error-policy #:app-error-policy
   ;; running and stopping
   #:run-app #:start-app #:stop-app #:stop-all-apps
   ;; talking to it
   #:app-send #:app-redraw #:app-wait-for-frame #:with-app-state #:reset-app
   ;; the registry
   #:*current-app* #:list-apps #:find-app
   ;; errors
   #:app-failure #:app-failure-p #:app-failure-kind #:app-failure-condition
   #:app-failure-description #:app-failure-count #:app-failure-time #:app-failure-message
   #:app-errors #:app-last-error #:app-clear-errors
   ;; restarts
   #:skip-message #:show-error-panel
   ;; inspection
   #:app-screen #:app-screen-string #:inspect-app #:inspect-in-emacs))
