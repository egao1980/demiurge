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

(deftest a-space-closes-after-who-reads-its-journal
  ;; the database closed under a reading: a busy error, a memory fault or a hang (#179)
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (journal (blackboard-journal:board-journal (space:space-board s)))
           (reading (bt2:make-semaphore))
           (read nil)
           (method nil))
      (space:space-write s "owner" :prompt "one")
      (setf method (defmethod task-protocol:journal-events ((slow (eql journal)) task)
                     (declare (ignorable task))
                     (bt2:signal-semaphore reading)
                     (sleep 0.5)
                     (call-next-method)))
      (unwind-protect
           (let ((thread (bt2:make-thread
                          (lambda ()
                            ;; as the op history of the tool reads it
                            (setf read (handler-case
                                           (length (task-protocol:journal-events
                                                    journal (blackboard-journal:board-journal-task
                                                             (space:space-board s))))
                                         (error (condition) condition)))))))
             (bt2:wait-on-semaphore reading)
             (space:close-space s)
             (ok (integerp read) "the reading had ended when the space was closed")
             (bt2:join-thread thread)
             (ok (signals (task-protocol:journal-events journal "any") 'space:space-not-open)
                 "and after that there is nothing to read"))
        (remove-method #'task-protocol:journal-events method)))))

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
