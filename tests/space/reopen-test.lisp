(in-package #:demiurge/space/tests)

;;; What is on the board when a space is closed is there when it is opened
;;; again, however it was written (issue #72).

(defun reopen (space dir)
  "Close SPACE and open the space of DIR from its files."
  (space:close-space space)
  (space:open-space (space:load-space dir)))

(defun board-state (space)
  "The sections of the board of SPACE, by name. :SPACE/MANIFEST is written by
every open and left out."
  (let ((board (space:space-board space)))
    (sort (loop for key in (bb:list-sections board)
                unless (eq key :space/manifest)
                  collect (cons key (bb:read-section board key)))
          #'string< :key #'car)))

(defun write-several (space)
  "Writes of one and of several sections by members, one removal among them."
  (space:space-write space "owner" :prompt "first")
  (space:space-write space "owner" :best "b")
  (space:with-space-member (space "owner")
    (bb:update-sections (space:space-board space)
                        (lambda (update)
                          (bb:write-section update :plan "P")
                          (bb:write-section update :collab/tasks '("t"))
                          (bb:remove-section update :best)))))

(defun merge-a-workspace (space)
  (let* ((board (space:space-board space))
         (workspace (bb:fork-workspace board "draft")))
    (space:with-space-member (space "owner")
      (bb:update-sections (bb:workspace-blackboard workspace)
                          (lambda (update)
                            (bb:write-section update :plan "merged")
                            (bb:write-section update :result "r")
                            (bb:remove-section update :prompt)))
      (bb:merge-workspace workspace))))

(deftest an-update-of-several-sections-survives-the-reopen
  (with-space-root (root)
    (multiple-value-bind (s dir) (load-fixture root)
      (space:open-space s)
      (write-several s)
      (let ((before (board-state s)))
        (with-open-space (again (reopen s dir))
          (ok (equal "P" (space:space-read again "owner" :plan)))
          (ok (equal '("t") (space:space-read again "owner" :collab/tasks)))
          (ng (bb:section-bound-p (space:space-board again) :best)
              "a removal inside the update too")
          (ok (equal "owner" (space:section-author again :plan)))
          (ok (equal before (board-state again))))))))

(deftest a-merged-workspace-survives-the-reopen
  (with-space-root (root)
    (multiple-value-bind (s dir) (load-fixture root)
      (space:open-space s)
      (write-several s)
      (merge-a-workspace s)
      (let ((before (board-state s)))
        (with-open-space (again (reopen s dir))
          (ok (equal "merged" (space:space-read again "owner" :plan)))
          (ok (equal "r" (space:space-read again "owner" :result)))
          (ng (bb:section-bound-p (space:space-board again) :prompt))
          (ok (equal before (board-state again))))))))

(deftest an-open-workspace-survives-the-reopen
  (with-space-root (root)
    (multiple-value-bind (s dir) (load-fixture root)
      (space:open-space s)
      (write-several s)
      (space:with-space-member (s "owner")
        (bb:write-section (bb:workspace-blackboard
                           (bb:fork-workspace (space:space-board s) "draft"))
                          :plan "draft"))
      (with-open-space (again (reopen s dir))
        (ok (equal "P" (space:space-read again "owner" :plan))
            "its writes are not on the board of the space")
        (let ((workspace (bb:get-workspace (space:space-board again) "draft")))
          (ok workspace)
          (ok (equal "draft" (bb:read-section (bb:workspace-blackboard workspace) :plan)))
          (space:with-space-member (again "owner")
            (bb:merge-workspace workspace))
          (ok (equal "draft" (space:space-read again "owner" :plan))))))))

;;; Snapshots

(defun journal-file (dir)
  (or (find "space.toml" (uiop:directory-files dir) :key #'file-namestring :test-not #'equal)
      (error "No journal in ~a." dir)))

(defun call-with-journal (dir function)
  "Call FUNCTION on the journal in DIR, the space being closed."
  (let ((connection (sql-protocol:connect
                     :driver :sqlite3
                     :database-name (uiop:native-namestring (journal-file dir)))))
    (unwind-protect
         (funcall function (task-backend-sql:make-sql-task-journal :connection connection))
      (sql-protocol:disconnect connection))))

(defun drop-before-the-snapshot (dir task)
  "Leave in the journal of DIR the newest snapshot of TASK and what follows, as
SNAPSHOT-BLACKBOARD :COMPACT does. The SQL journal has no
DELETE-TASK-EVENTS-BEFORE yet (task-backend-sql#14), so the events are read and
the file is written again."
  (let* ((events (call-with-journal dir (lambda (journal)
                                          (task-protocol:journal-events journal task))))
         (snapshot (position "snapshot-blackboard" events
                             :from-end t :test #'equal
                             :key (lambda (event)
                                    (and (typep event 'task-protocol:step-completed)
                                         (task-protocol:step-name event)))))
         (connection nil))
    (assert (plusp snapshot))
    (let ((file (journal-file dir)))
      (delete-file file)
      (setf connection (sql-protocol:connect :driver :sqlite3
                                             :database-name (uiop:native-namestring file)))
      (unwind-protect
           (let ((journal (task-backend-sql:make-sql-task-journal :connection connection
                                                                  :ensure-schema t)))
             (dolist (event (nthcdr snapshot events))
               (task-protocol:append-event journal event)))
        (sql-protocol:disconnect connection)))))

(deftest-parametrize a-journal-with-a-snapshot-opens
    ((compacted) :ids ("snapshot" "compacted") (nil) (t))
  (with-space-root (root)
    (multiple-value-bind (s dir) (load-fixture root)
      (space:open-space s)
      (write-several s)
      (merge-a-workspace s)
      (let* ((board (space:space-board s))
             (task (blackboard-journal:board-journal-task board)))
        (blackboard-journal:snapshot-blackboard board)
        (space:with-space-member (s "owner")
          (bb:update-sections board (lambda (update)
                                      (bb:write-section update :best "after")
                                      (bb:remove-section update :result))))
        (let ((before (board-state s)))
          (space:close-space s)
          (when compacted
            (drop-before-the-snapshot dir task))
          (with-open-space (again (space:load-space dir))
            (ok (equal "merged" (space:space-read again "owner" :plan)))
            (ok (equal "after" (space:space-read again "owner" :best)))
            (ok (equal before (board-state again)))
            (testing "and goes on from there"
              (space:space-write again "owner" :plan "later")
              (let ((before (board-state again)))
                (space:close-space again)
                (space:open-space again)
                (ok (equal before (board-state again)))))))))))

;;; Nothing runs again

(deftest-parametrize reopening-runs-no-expert-for-what-was-there
    ((snapshot) :ids ("events" "snapshot") (nil) (t))
  (with-space-root (root)
    (setf (car *calls*) 0)
    (multiple-value-bind (s dir)
        (function-space root (section-entry "count")
                        (function-entry "counter" "s5a-counting" '("collab/tasks") "count"))
      (space:open-space s)
      (write-several s)
      (settle s)
      (write-several s)
      (settle s)
      (when snapshot
        ;; a KSAR is on the agenda when the snapshot is taken
        (space:space-write s "owner" :collab/tasks '("u"))
        (blackboard-journal:snapshot-blackboard (space:space-board s)))
      (let ((expected (if snapshot 2 1)))
        (with-open-space (again (reopen s dir))
          (ok (= 1 (bb:agenda-size (space:space-board again)))
              "only the derived section is computed again, once")
          (let ((calls (car *calls*)))
            (settle again)
            (ok (= (1+ calls) (car *calls*))))
          (ok (eql expected (bb:read-section (space:space-board again) :count)))
          (ok (equal "counter" (space:section-author again :count))))))))

;;; A closed space

(deftest the-board-of-a-closed-space-takes-no-write
  ;; The board may still be held by a thread. Its journal is gone: a write that
  ;; seemed to succeed would be lost.
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (old (space:space-board s)))
      (write-several s)
      (space:close-space s)
      (flet ((write-old ()
               (space:with-space-member (s "owner")
                 (bb:write-section old :plan "late"))))
        (ok (signals (write-old) 'space:space-not-open))
        (space:open-space s)
        (ok (signals (write-old) 'space:space-not-open) "nor when the space is open again")
        (ok (equal "P" (bb:read-section old :plan)))
        (ok (equal "P" (space:space-read s "owner" :plan)))
        (ok (null (blackboard-journal:board-journal old))
            "and the journal does not hold it"))
      (space:close-space s))))

(deftest a-space-closes-while-why-ran-reads-its-journal
  ;; A console asks for the last choice on a thread of its own. Without the lock a few closes
  ;; in a hundred failed, so there are many. The reader stops by itself: one that never
  ;; does keeps the lock from the close for seconds on Linux.
  (with-space-root (root)
    (let ((s (load-fixture root))
          (failures '()))
      (loop repeat 100
            do (space:open-space s)
               (let ((reader (bordeaux-threads-2:make-thread
                              (lambda ()
                                (handler-case (loop repeat 20 do (space:why-ran s))
                                  (space:space-not-open () nil)
                                  (error (condition) (type-of condition)))))))
                 (sleep (random 0.003))
                 (handler-case (space:close-space s)
                   (error (condition) (push (type-of condition) failures)))
                 (let ((failure (bordeaux-threads-2:join-thread reader)))
                   (when failure (push failure failures)))))
      (ok (equal '() failures)))))
