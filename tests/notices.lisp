;;;; tests/notices.lisp

(in-package #:tuilisp/tests)

(def-suite notices :in tuilisp)
(in-suite notices)

(test messages-expire-as-time-passes
  (let ((notices (make-notices)))
    (notices-push notices "saved" :seconds 1)
    (notices-push notices "slow" :kind :warning)
    (is (not (notices-tick notices 0.5)))
    (is (notices-tick notices 0.5))
    (is (equal '("slow") (mapcar #'notice-text (notices-list notices))))
    (is (notices-tick notices 5))
    (is (null (notices-list notices)))))
