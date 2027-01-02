(in-package #:demiurge/space/tests)

;;; What ends with a space, and the record of what is evaluated in the instance
;;; (docs/IMAGES.md, sections 2 and 5).

(deftest what-was-started-for-a-space-ends-with-it
  (with-space-root (root)
    (let ((s (load-fixture root)) (called '()))
      (ok (signals (space:call-at-close s :a (lambda ())) 'space:space-not-open))
      (space:open-space s)
      (space:call-at-close s :a (lambda () (push :old called)))
      (space:call-at-close s :a (lambda ()
                                  (push (space:space-open-p s) called)))
      (space:call-at-close s :b (lambda () (push :taken-back called)))
      (space:call-at-close s :b nil)
      (space:call-at-close s :c (lambda () (error "does not stop the rest")))
      (handler-bind ((warning #'muffle-warning)) (space:close-space s))
      (ok (equal '(t) called) "once, while the space is open")
      (ng (space:space-open-p s))
      (space:open-space s)
      (space:close-space s)
      (ok (equal '(t) called) "and not at the next close"))))

(deftest an-evaluation-is-recorded
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (signals (space:record-evaluation s "owner" "(+ 1 2)") 'space:space-not-open)
          "what cannot be written down is an error")
      (space:open-space s)
      (ok (eql 1 (space:record-evaluation s "owner" "(+ 1 2)")))
      (ok (eql 2 (space:record-evaluation s "owner" "(setf (password) \"x\")")))
      (let ((last (space:space-read s "owner" "space/evaluation")))
        (ok (eql 2 (getf last :number)))
        (ok (equal "owner" (getf last :who)))
        (ok (integerp (getf last :at)))
        (ok (equal "(setf (password) \"x\")" (getf last :form))))
      (testing "the journal has each"
        (let ((forms (loop for change in (space:space-changes s)
                           when (string-equal "space/evaluation" (symbol-name (getf change :key)))
                             collect (getf (getf change :value) :form))))
          (ok (equal '("(+ 1 2)" "(setf (password) \"x\")") forms))))
      (testing "nobody else writes it, and no agent reads it"
        (ok (eq :forbid (effect s "owner" "write" "space/evaluation")))
        (ok (eq :permit (effect s "owner" "read" "space/evaluation")))
        (ok (eq :forbid (effect s "claude-win" "read" "space/evaluation"))))
      (testing "the count goes on after a reopen"
        (space:close-space s)
        (space:open-space s)
        (ok (eql 3 (space:record-evaluation s "owner" "t")))))))
