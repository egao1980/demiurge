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

(defun rewrite-with-lists (dir task)
  "Write the journal of DIR as the versions before 0.30.1 did: no vector in a record."
  (labels ((lists (tree)
             (cond ((consp tree) (cons (lists (car tree)) (lists (cdr tree))))
                   ((simple-vector-p tree)
                    (if (and (= 1 (length tree)) (symbolp (svref tree 0)))
                        (svref tree 0)  ; the key of a section
                        (map 'list #'lists tree)))
                   (t tree))))
    (let ((events (call-with-journal dir (lambda (journal)
                                           (task-protocol:journal-events journal task))))
          (file (journal-file dir)))
      (delete-file file)
      (let ((connection (sql-protocol:connect :driver :sqlite3
                                              :database-name (uiop:native-namestring file))))
        (unwind-protect
             (let ((journal (task-backend-sql:make-sql-task-journal :connection connection
                                                                    :ensure-schema t)))
               (dolist (event events)
                 (when (typep event 'task-protocol:step-completed)
                   (setf (task-protocol:step-result event)
                         (lists (task-protocol:step-result event))))
                 (task-protocol:append-event journal event)))
          (sql-protocol:disconnect connection))))))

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

(defun sensitive-names-space (root)
  "A space whose experts password-a, b, secret-c and d, and some sections, have
sensitive names. Second value: its directory."
  (dolist (name '("password-a" "b" "secret-c" "d"))
    (space:register-expert-function (format nil "s5d-~a" name)
                                    (lambda (&rest inputs) (format nil "~s" inputs))))
  (let ((s (impasse-space root
                          (control-entries "focus" "goal")
                          (section-entry "s5e/secrets") (section-entry "s5e/cause")
                          (section-entry "team/tokens") (section-entry "more")
                          (abc-entry "password-a" "in" "team/tokens" "more")
                          (abc-entry "b" "in") (abc-entry "secret-c" "in")
                          (abc-entry "d" "in"))))
    (values s (space:space-directory s))))

(defun write-sensitive-names (space)
  "Steps whose records list those names: a choice, a tie, a goal and a failed attempt."
  (space:space-write space "owner" :space/control/focus '("password-a" "b"))
  (space:space-write space "owner" :team/tokens 3)
  (space:space-write space "owner" :more 4)
  (space:space-write space "owner" :in 1)
  (settle space)
  (space:space-write space "owner" :space/control/goal '("s5e/secrets" "s5e/cause"))
  (space:run-space space)
  (let ((id (loop for (key . value) in (impasse-records space)
                  when (eq :goal (getf value :kind)) return (getf value :id))))
    (try space "claude-win" id :s5e/cause "password=hunter2")
    (space:fail-impasse space "claude-win" id "token=hunter2 is no cause"))
  (space:run-space space))

(defun impasse-records (space)
  (loop for key in (bb:list-sections (space:space-board space))
        for value = (bb:read-section (space:space-board space) key)
        when (and (uiop:string-prefix-p "SPACE/IMPASSE/" (string key)) (getf value :id))
          collect (cons key value)))

(defun without-secrets (tree)
  "TREE with each text that is a secret, or stands for one, as :SECRET."
  (cond ((and (stringp tree) (search "Nothing gives" tree)) :text) ; a sentence, no list
        ((and (stringp tree) (or (search "hunter2" tree) (search "secret-ref" tree)
                                 (search "password=" tree) (search "token=" tree)))
         :secret)
        ((and (consp tree) (eq :secret-ref (first tree))) :secret)
        ((consp tree) (cons (without-secrets (car tree)) (without-secrets (cdr tree))))
        (t tree)))

(defun recorded-names (space)
  "What the records of SPACE say: its own sections, the metadata of every write, and why
the experts ran."
  (let ((board (space:space-board space)))
    (without-secrets
     (list (loop for key in (sort (bb:list-sections board) #'string<)
                 when (uiop:string-prefix-p "SPACE/" (string key))
                   collect (list key (bb:read-section board key)
                                 (nth-value 1 (blackboard-journal:section-last-event board key))))
           (loop for name in '("password-a" "b" "secret-c")
                 collect (space:why-ran space name))))))

(defun file-text (path)
  "The bytes of PATH as characters."
  (uiop:read-file-string path :external-format :latin-1))

(deftest-parametrize sensitive-names-stay-in-the-records
    ((way) :ids ("reopened" "snapshot" "compacted") (:reopen) (:snapshot) (:compact))
  (with-space-root (root)
    (multiple-value-bind (s dir) (sensitive-names-space root)
      (space:open-space s)
      (write-sensitive-names s)
      (let* ((board (space:space-board s))
             (task (blackboard-journal:board-journal-task board))
             (manifest (bb:read-section board :space/manifest))
             (before (if (eq way :compact)
                         (list (first (recorded-names s)))
                         (recorded-names s))))
        (ok (equal '("password-a" "b" "secret-c" "d") (last (getf manifest :experts) 4)))
        (ok (search "\"password-a\" \"b\"" (format nil "~s" before)))
        (unless (eq way :reopen)
          (blackboard-journal:snapshot-blackboard board))
        (space:close-space s)
        (when (eq way :compact)
          (drop-before-the-snapshot dir task))
        (ok (not (search "hunter2" (file-text (journal-file dir)))) "the secrets are not in the file")
        (with-open-space (again (space:load-space dir))
          (ok (equal manifest (bb:read-section (space:space-board again) :space/manifest)))
          (let ((after (recorded-names again)))
            (loop for old in (first before)
                              for new = (assoc (first old) (first after))
                              do (ok (equal old new) (princ-to-string (first old))))
            (when (rest before)
              (ok (equal (second before) (second after))))))))))

(deftest a-list-a-member-writes-is-redacted-as-before
  (with-space-root (root)
    (multiple-value-bind (s dir) (sensitive-names-space root)
      (space:open-space s)
      (space:space-write s "owner" :in '(:members ("login" "password" "hunter2")
                                         :from ("password" "hunter2")))
      (space:close-space s)
      (ok (not (search "hunter2" (file-text (journal-file dir)))))
      (with-open-space (again (space:load-space dir))
        (ok (equal '(:members ("login" "password" (:secret-ref "password"))
                     :from ("password" (:secret-ref "password")))
                   (space:space-read again "owner" :in)))))))

(deftest a-space-of-an-older-version-opens
  "Its journal has the names in lists."
  (with-space-root (root)
    (multiple-value-bind (s dir) (abc-space root "focus")
      (space:open-space s)
      (space:space-write s "owner" :space/control/focus '("c" "a"))
      (order-after s 1)
      (let ((task (blackboard-journal:board-journal-task (space:space-board s)))
            (before (board-state s))
            (why (space:why-ran s "c")))
        (blackboard-journal:snapshot-blackboard (space:space-board s))
        (space:close-space s)
        (rewrite-with-lists dir task)
        (with-open-space (again (space:load-space dir))
          (ok (equal before (board-state again)))
          (ok (equal why (space:why-ran again "c"))))))))

;;; #110: names with "secret" or "password" in them stay in what the space records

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
              "only the derived section is looked at again, once")
          (let ((calls (car *calls*)))
            (settle again)
            (ok (= (if snapshot (1+ calls) calls) (car *calls*))
                "its function runs when what it reads is not what it was"))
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

(deftest a-space-closes-while-its-changes-are-read
  ;; The console reads what happened on a thread of its own.
  (with-space-root (root)
    (let ((s (load-fixture root))
          (failures '()) (told '()))
      (space:open-space s)
      (testing "what changed, after an event"
        (let ((events (mapcar (lambda (change) (getf change :event)) (space:space-changes s))))
          (ok events)
          (ok (equal (rest events) (mapcar (lambda (change) (getf change :event))
                                           (space:space-changes s :after (first events)))))))
      (space:close-space s)
      (loop repeat 80
            do (space:open-space s)
               (let ((reader (bordeaux-threads-2:make-thread
                              (lambda ()
                                (handler-case (loop while (space:space-changes s)
                                                    ;; a reader without a rest keeps the lock from the close
                                                    do (sleep 0.0005)
                                                    finally (return :none))
                                  (error (condition) (type-of condition)))))))
                 (sleep (random 0.01))
                 (handler-case (space:close-space s)
                   (error (condition) (push (type-of condition) failures)))
                 (pushnew (bordeaux-threads-2:join-thread reader) told)))
      (ok (equal '() failures))
      (ok (equal '(:none) told) "a closed space has no changes to tell"))))
