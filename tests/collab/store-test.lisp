(in-package #:demiurge/collab/tests)

;;; docs/SPACE-S7.md: the store whose records are sections. The store cases of
;;; collab-protocol run on it as well (RUN-SUITES).

(defun some-of-everything (store)
  (c:register-host store "mac" :os "macos" :offers '(:os "macos"))
  (c:announce store "l1" "mac" :repo "r1" :item "egao1980/R1#5" :pids '(7))
  (c:announce store "l1" "mac")
  (c:reserve-version store "r1" "0.2.0" "l1")
  (c:mark-published store "r1" "0.1.0" :lane "l1" :host "mac")
  (c:post-message store '(:lane "l1") :question "Which port?" :author "l2" :host "win"
                                                              :data '(:n 1))
  (c:read-inbox store "l1" "mac")
  (c:post-message store '(:lane "l2") :answer "7392" :author "l1" :host "mac" :reply-to 2)
  (c:post-task store "one" "l1" :host "mac" :needs '(:os "windows"))
  (c:post-task store "two" "l1")
  (c:take-task store "l2" :host "win" :id 2)
  (c:report-result store 2 "l2" :pass)
  (c:post-task store "three" "l1")
  (c:delete-task store 3)
  store)

(defun record-sections (space)
  (remove-if-not (lambda (key) (uiop:string-prefix-p "MEMBER.COLLAB/" (string key)))
                 (bb:list-sections (space:space-board space))))

(defun updates (space function)
  "Call FUNCTION. The updates of the board of SPACE that it made: each is one event."
  (let ((board (space:space-board space))
        (count 0))
    (bb:add-section-write-interceptor board 'count (lambda (board changes)
                                                     (declare (ignore board changes))
                                                     (incf count)))
    (unwind-protect (funcall function)
      (bb:remove-section-write-interceptor board 'count))
    count))

;;; Sections

(deftest each-record-is-a-section
  (with-space-store (space store)
    (some-of-everything store)
    (ok (equal (mapcar #'string (record-sections space))
               (mapcar #'string (remove-duplicates (record-sections space)))))
    (ok (= (length (c:store-records store)) (length (record-sections space))))
    (testing "read under the name of the record, with its author"
      (let ((row (space:space-read space "win" "member.collab/message/2")))
        (ok (equal '(:message 2) (subseq row 0 2)))
        (ok (equal "Which port?" (getf (third row) :text))))
      (ok (equal "collab" (space:section-author space :member.collab/message/2)))
      (ok (space:space-read space "win" "member.collab/lane/l1"))
      (ok (space:space-read space "win" "member.collab/lane/l1/egao1980%2f;%52;1#5")))))

(deftest names-never-meet
  (with-space-store (space store)
    (let ((names '("a/b" "a" "A" "a%2f;b" "%41;" "b" "ß" "ss" "ı" "i")))
      (dolist (lane names)
        (dolist (item (cons nil names))
          (c:announce store lane "mac" :item item)))
      (ok (= 110 (count-if (lambda (key) (search "/LANE/" (string key)))
                           (record-sections space))))
      (ok (= 110 (length (c:list-announcements (reopened space))))))))

(deftest an-op-is-one-event
  (with-space-store (space store)
    (some-of-everything store)
    (c:take-task store "l9" :id 1)
    (dolist (op (list (lambda () (c:mark-published store "r1" "0.2.0"))
                      (lambda () (c:report-result store 1 "l9" :pass))
                      (lambda () (c:read-inbox store "l1" "mac"))
                      (lambda () (c:release-lane store "l1"))))
      (ok (= 1 (updates space op))))
    (testing "and one that changes nothing is none"
      (ok (zerop (updates space (lambda ()
                                  (c:read-inbox store "l1" "mac" :peek t)
                                  (c:list-tasks store)
                                  (c:release-lane store "l1"))))))))

(deftest only-the-store-writes-them
  (with-space-store (space store)
    (c:post-message store :everyone :notice "mine")
    (dolist (member '("win" "owner" "guest"))
      (ok (signals (space:space-write space member "member.collab/message/1" "forged")
                   'space:space-forbidden)))
    (ok (equal "mine" (c:message-text (c:find-message store 1))))))

;;; Restart

(deftest a-restart-keeps-every-record
  (with-space-store (space store)
    (let ((before (c:store-records (some-of-everything store)))
          (store (reopened space)))
      (ok (same-rows-p before (c:store-records store)))
      (ok (= 5 (c:message-cursor (c:post-message store :everyone :notice "next"))))
      (ok (= 4 (c:task-id (c:post-task store "next" "l1")))
          "the id of a deleted task is not used again")
      (ok (signals (c:reserve-version store "r1" "0.2.0" "l2") 'c:version-held))
      (ok (equal '("7392" "next") (mapcar #'c:message-text
                                          (c:inbox-messages (c:read-inbox store "l2" "win"))))))))

(deftest sensitive-names-in-keys-keep-their-records
  ;; demiurge#110: the record after the key "secret-lane" was hidden
  (flet ((fill-store (store)
           (c:register-host store "password-host" :os "macos")
           (c:register-host store "win" :os "windows")
           (c:announce store "secret-lane" "password-host" :repo "token-repo" :item "o/token-repo#5")
           (c:reserve-version store "token-repo" "0.2.0" "secret-lane")
           (c:mark-published store "token-repo" "0.1.0" :lane "secret-lane" :host "password-host")
           (c:post-message store '(:lane "secret-lane") :question "Which port?" :author "l2" :host "win")
           (c:read-inbox store "secret-lane" "password-host")
           store))
    (with-space-store (space store)
      (let ((before (c:store-records (fill-store store))))
        (ok (same-rows-p before (c:store-records (setf store (reopened space)))))
        (blackboard-journal:snapshot-blackboard (space:space-board space))
        (ok (same-rows-p before (c:store-records (setf store (reopened space)))))
        (testing "a secret in a record is hidden"
          (c:post-message store '(:lane "secret-lane") :notice "password=hunter2"
                                                       :author "l2" :host "win" :data '(:argv ("login" "--password" "hunter2")))
          (let ((text (format nil "~s" (c:store-records (reopened space)))))
            (ok (search "--password" text))
            (ok (not (search "hunter2" text)))))))))

(deftest a-store-ends-with-its-board
  (with-space-store (space store)
    (c:post-message store :everyone :notice "one")
    (ok (signals (collab:make-space-store space) 'collab:space-store-error))
    (space:close-space space)
    (ok (signals (c:post-message store :everyone :notice "closed") 'space:space-not-open))
    (space:open-space space)
    (ok (signals (c:post-message store :everyone :notice "the old store") 'space:space-not-open))
    (ok (= 1 (c:board-cursor store)))
    (let ((new (collab:make-space-store space)))
      (ok (= 2 (c:message-cursor (c:post-message new :everyone :notice "two")))))))

(deftest a-writer-without-a-rule-is-refused
  (with-space-store (space store)
    (space:accept-policy space (policy-protocol:parse-policy
                                '(defpolicy "strict" ()
                                  (forbid :action "write" :resource "member.collab/*")
                                  (default (permit)))))
    (ok (signals (c:post-message store :everyone :notice "x") 'space:space-forbidden))
    (ok (zerop (c:board-cursor store)))
    (ok (null (record-sections space)))))

;;; Threads

(defun in-threads (count function)
  "Call FUNCTION with 0 .. COUNT-1, each in a thread, all at once. Their values."
  (let* ((go nil)
         (threads (loop for n below count
                        collect (let ((n n))
                                  (bt2:make-thread
                                   (lambda ()
                                     (loop until go do (bt2:thread-yield))
                                     (funcall function n)))))))
    (setf go t)
    (mapcar #'bt2:join-thread threads)))

(deftest a-task-is-taken-once
  (with-space-store (space store)
    (dotimes (n 20)
      (c:post-task store "work" "l0"))
    (let ((taken (apply #'append
                        (in-threads 8 (lambda (n)
                                        (loop for task = (c:take-task store (format nil "l~d" n))
                                              while task
                                              collect (c:task-id task)))))))
      (ok (equal (loop for id from 1 to 20 collect id) (sort taken #'<))))
    (testing "one task by its id"
      (let* ((id (c:task-id (c:post-task store "one" "l0")))
             (takers (remove nil (in-threads 8 (lambda (n)
                                                 (handler-case
                                                     (c:task-taker
                                                      (c:take-task store (format nil "l~d" n) :id id))
                                                   (c:task-already-taken () nil)))))))
        (ok (= 1 (length takers)))
        (ok (equal (first takers) (c:task-taker (c:find-task (reopened space) id))))))))

(deftest a-version-has-one-holder
  (with-space-store (space store)
    (let ((holders (remove nil (in-threads 8 (lambda (n)
                                               (handler-case
                                                   (c:reservation-lane
                                                    (c:reserve-version store "r1" "0.2.0"
                                                                       (format nil "l~d" n)))
                                                 (c:version-held () nil)))))))
      (ok (= 1 (length holders)))
      (testing "the others take the next ones"
        (let ((versions (in-threads 8 (lambda (n)
                                        (handler-bind ((c:version-held #'c:take-next-version))
                                          (c:reservation-version
                                           (c:reserve-version store "r2" "0.1.0"
                                                              (format nil "l~d" n))))))))
          (ok (= 8 (length (remove-duplicates versions :test #'equal))))
          (ok (= 9 (length (c:list-reservations (reopened space))))))))))

(deftest a-wait-holds-nothing
  (with-space-store (space store)
    (let ((waiting (bt2:make-thread
                    (lambda () (mapcar #'c:message-text (c:wait-messages store :timeout 20))))))
      (testing "the board, the agenda and the store go on while a lane waits"
        (c:announce store "l1" "mac")
        (space:run-space space :timeout 5)
        (ok (zerop (bb:agenda-size (space:space-board space))))
        (ok (bt2:thread-alive-p waiting)))
      (c:post-message store :everyone :notice "news")
      (ok (equal '("news") (bt2:join-thread waiting))))))

;;; A crash in the middle of an op

(defparameter *big-ops*
  (list (list "mark-published" (lambda (s) (c:mark-published s "r1" "0.2.0")))
        (list "report-result" (lambda (s) (c:report-result s 1 "l9" :pass)))
        (list "release-lane" (lambda (s) (c:release-lane s "l1")))
        (list "read-inbox" (lambda (s) (c:read-inbox s "l2" "win")))
        (list "answer" (lambda (s) (c:post-message s :everyone :answer "a" :reply-to 2)))
        (list "award-task" (lambda (s) (c:award-task s 4 "l1")))))

(deftest-parametrize a-crash-leaves-all-of-an-op-or-nothing
    ((name op) :rows *big-ops*)
  (with-space-store (space store)
    (some-of-everything store)
    (c:take-task store "l9" :id 1)
    (c:place-bid store (c:task-id (c:call-for-bids store "four" "l1")) "l2" :host "win" :cost 2)
    (let ((board (space:space-board space))
          (before (c:store-records store))
          (on-disk '()))
      (flet ((look (id)
               (bb:add-section-write-interceptor
                board id (lambda (board changes)
                           (declare (ignore board changes))
                           (push (records-in-copy space) on-disk)))))
        ;; runs after the journal has the event and before memory has the change
        (look 'after-the-journal)
        (funcall op store)
        (bb:remove-section-write-interceptor board 'after-the-journal))
      (let ((after (c:store-records store)))
        (ok (not (same-rows-p before after)) name)
        (ok (= 1 (length on-disk)) "the op is one write")
        (ok (same-rows-p after (first on-disk)) "a process killed there has all of it"))
      (testing "killed before the write, or a write that fails: nothing of it"
        (let ((before (c:store-records store)))
          (space:accept-policy
           space (policy-protocol:parse-policy
                  '(defpolicy "one-of-them-fails" ()
                    (forbid :action "write" :resource "member.collab/counter/message")
                    (default (permit)))))
          (ok (signals (c:mark-repo-created store "r9") 'space:space-forbidden))
          (ok (same-rows-p before (c:store-records store)))
          (ok (same-rows-p before (records-in-copy space))))))))

;;; Import

(deftest import-from-a-sqlite-file
  (let ((dir (fresh-directory)))
    (unwind-protect
         (let ((old (some-of-everything (open-store dir))))
           (let* ((records (c:store-records old))
                  (space (make-space (ensure-directories-exist (merge-pathnames "space/" dir))))
                  (count (collab:import-collab-records space old)))
             (unwind-protect
                  (let ((store (collab:make-space-store space)))
                    (ok (= (length records) count))
                    (ok (same-rows-p records (c:store-records store)))
                    (testing "read marks: what a lane has read there is not news here"
                      (ok (equal '("Task 2: pass.")
                                 (mapcar #'c:message-text
                                         (c:inbox-messages (c:read-inbox store "l1" "mac"))))
                          "the question it has read is not among them")
                      (ok (equal '("7392") (mapcar #'c:message-text
                                                   (c:inbox-messages
                                                    (c:read-inbox store "l2" "win" :limit 1))))))
                    (testing "cursors and task ids go on"
                      (ok (= (1+ (c:board-cursor old))
                             (c:message-cursor (c:post-message store :everyone :notice "next"))))
                      (ok (= 4 (c:task-id (c:post-task store "next" "l1")))))
                    (testing "once"
                      (ok (signals (collab:import-collab-records space old)
                                   'collab:space-store-error))
                      (let ((now (c:store-records store)))
                        (ok (same-rows-p now (c:store-records (reopened space))))))
                    (testing "the file is as it was"
                      (ok (same-rows-p records (c:store-records old)))))
               (space:close-space space)))
           (sql:close-store old))
      (uiop:delete-directory-tree dir :validate t))))

(deftest a-bad-import-leaves-nothing
  (let* ((dir (fresh-directory))
         (space (make-space dir)))
    (unwind-protect
         (progn
           (ok (signals (collab:import-collab-records
                         space '((:host "mac" (:last-seen 1)) (:cat 1 2)))
                        'c:unknown-record))
           (ok (null (record-sections space)))
           (ok (= 1 (collab:import-collab-records space '((:host "mac" (:last-seen 1)))))))
      (space:close-space space)
      (uiop:delete-directory-tree dir :validate t))))
