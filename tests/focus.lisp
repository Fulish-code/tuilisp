;;;; tests/focus.lisp

(in-package #:tuilisp/tests)

(def-suite focus :in tuilisp)
(in-suite focus)

(test tab-and-shift-tab-go-round-the-fields
  (let ((fields '(:name :password :ok)))
    (is (eq :password (focus-handle-event :name fields (key-event :tab))))
    ;; a terminal sends Shift+Tab as :BACKTAB with the shift modifier
    (is (eq :ok (focus-handle-event :name fields (key-event :backtab :modifiers :shift))))
    (is (eq :ok (focus-handle-event :name fields (key-event :backtab))))
    (is (eq :name (focus-handle-event :ok fields (key-event :tab))))
    (is (null (focus-handle-event :name fields (key-event :enter))))
    (is (null (focus-handle-event :name '() (key-event :tab))))))
