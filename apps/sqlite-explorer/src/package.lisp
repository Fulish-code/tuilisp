;;;; apps/sqlite-explorer/src/package.lisp

(defpackage #:tuilisp-sqlite
  (:use #:cl #:tuilisp)
  (:export
   ;; database interface
   #:database #:database-name #:database-read-only-p #:database-error #:database-error-message
   #:db-objects #:db-schema #:db-row-count #:db-rows #:db-query
   #:result #:make-result #:result-columns #:result-rows #:result-truncated-p
   #:column-info #:make-column-info #:column-info-name #:column-info-type #:column-info-not-null-p
   #:column-info-default #:column-info-primary-key
   ;; sqlite3 driver
   #:open-sqlite3 #:find-sqlite3 #:read-only-violation
   ;; text input widget
   #:input-state #:make-input-state #:input-state-text #:input-state-cursor #:input-state-scroll
   #:input-state-history #:input-set-text #:input-insert #:input-handle-event #:text-input
   #:input-cursor-column #:make-text-input
   ;; application
   #:explorer #:make-explorer #:run #:main))
