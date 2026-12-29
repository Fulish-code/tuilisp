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

(test messages-are-boxed-in-the-top-right-corner
  (let ((notices (make-notices))
        (buffer (buffer (rect 0 0 10 4))))
    (notices-push notices "ok")
    (notices-push notices "no room")
    (render-stateful (make-notices-view) (buffer-area buffer) buffer notices)
    (let ((rows (buffer-row-strings buffer)))
      (is (search "│ok│" (second rows)))
      (is (equal "          " (fourth rows))))))
