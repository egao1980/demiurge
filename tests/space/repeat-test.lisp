(in-package #:demiurge/space/tests)

;;; An expert makes a call once for the same inputs, however often its space is opened
;;; (docs/SPACE-S5A.md, #215), and a call that is due is made.

(defvar *request-ids* '()
  "The request ids the chat was given, newest first, those of a call that never came back too.")

(defvar *in-call* nil
  "Called with no arguments when the chat has the text and before the call returns, or NIL.")

(defvar *after-call* nil
  "Called with no arguments when a call has returned, or NIL.")

(defun send (text)
  "Post TEXT to the chat as announcer. Unlike POST it signals what goes wrong."
  (prog1 (space:space-call-tool *chat* "announcer" "chat/post" (list :text text)
                                (lambda (request-id)
                                  (push request-id *request-ids*)
                                  (when *chat-down-p*
                                    (error "the chat is down"))
                                  (push text *posts*)
                                  (when *in-call*
                                    (funcall *in-call*))
                                  "sent"))
    (when *after-call*
      (funcall *after-call*))))

(defun ensure-senders ()
  (space:register-expert-function "s215-send" #'send)
  (space:register-expert-function
   "s215-send-twice"
   (lambda (note)
     (send (format nil "~a (1)" note))
     (send (format nil "~a (2)" note)))))

(defun sender (function &optional (section "announced"))
  (function-entry "announcer" function '("note") section))

(defmacro with-senders ((space function) &body body)
  "SPACE is open, its expert announcer calls FUNCTION for each note, and nothing was sent."
  `(progn
     (ensure-senders)
     (setf *request-ids* '() *in-call* nil *after-call* nil)
     (with-chat (,space (sender ,function))
       (settle ,space)
       ,@body)))

(defun open-again (space)
  "Close SPACE, open it, and let its experts run. Returns what was posted, oldest first."
  (space:close-space space)
  (space:open-space space)
  (settle space)
  (reverse *posts*))

(defun copy-of-files (space)
  "A copy of the directory of SPACE, with the journal as it would be found if the process
were killed now."
  (let* ((from (space:space-directory space))
         (to (uiop:ensure-directory-pathname
              (merge-pathnames (unique "killed") (uiop:pathname-parent-directory-pathname from)))))
    (labels ((copy (from to)
               (ensure-directories-exist to)
               (dolist (file (uiop:directory-files from))
                 (uiop:copy-file file (merge-pathnames (file-namestring file) to)))
               (dolist (directory (uiop:subdirectories from))
                 (copy directory
                       (merge-pathnames (format nil "~a/" (first (last (pathname-directory
                                                                        directory))))
                                        to)))))
      (copy from to))
    to))

(defun rewrite-results (dir function)
  "Put FUNCTION of each result in the journal of DIR, a plist, in its place."
  (let ((file (journal-file dir)))
    (let ((events (call-with-journal
                   dir (lambda (journal)
                         (loop for task in (task-protocol:journal-task-ids journal)
                               append (task-protocol:journal-events journal task))))))
      (delete-file file)
      (let ((connection (sql-protocol:connect :driver :sqlite3
                                              :database-name (uiop:native-namestring file))))
        (unwind-protect
             (let ((journal (task-backend-sql:make-sql-task-journal :connection connection
                                                                    :ensure-schema t)))
               (dolist (event events)
                 (when (typep event 'task-protocol:step-completed)
                   (setf (task-protocol:step-result event)
                         (funcall function (task-protocol:step-result event))))
                 (task-protocol:append-event journal event)))
          (sql-protocol:disconnect connection))))))

(defun without-fields (tree fields)
  "TREE without the FIELDS of each plist in it. :COMPUTED is an origin too: a field has a value
that is no keyword."
  (cond ((not (consp tree)) tree)
        ((and (member (car tree) fields) (consp (cdr tree)) (not (keywordp (cadr tree))))
         (without-fields (cddr tree) fields))
        (t (cons (without-fields (car tree) fields) (without-fields (cdr tree) fields)))))

(defun make-older (space &rest fields)
  "Close SPACE and take FIELDS out of its journal, which older versions did not write."
  (space:close-space space)
  (rewrite-results (space:space-directory space)
                   (lambda (result) (without-fields result fields))))

;;; Not again

(deftest-parametrize an-expert-with-its-result-calls-nothing-when-its-space-is-opened
    ((compacted) :ids ("journal" "compacted") (nil) (t))
  (with-senders (s "s215-send")
    (space:space-write s "owner" :note "Four builds.")
    (settle s)
    (ok (equal '("Four builds.") *posts*))
    (when compacted
      (compact s))
    (let ((why (space:entry-justification s :announced)))
      (ok (equal '("Four builds.") (open-again s)))
      (let ((steps (journal-length s)))
        (ok (equal '("Four builds.") (open-again s)))
        (ok (= (journal-length s) (+ 2 steps)) "the start of a task and the manifest"))
      (ok (equal why (space:entry-justification s :announced))))
    (testing "and the next note is sent"
      (space:space-write s "owner" :note "Five builds.")
      (settle s)
      (ok (equal '("Five builds." "Four builds.") *posts*)))))

(deftest two-writes-before-it-runs-are-one-call
  (with-senders (s "s215-send")
    (space:space-write s "owner" :note "Four builds.")
    (space:space-write s "owner" :note "Five builds.")
    (settle s)
    (ok (equal '("Five builds.") *posts*))))

(deftest an-input-that-is-again-what-it-was-is-no-call
  (with-senders (s "s215-send")
    (space:space-write s "owner" :note "Four builds.")
    (settle s)
    (space:space-write s "owner" :note "Five builds.")
    (space:space-write s "owner" :note "Four builds.")
    (ok (equal '("Four builds.") (open-again s)))
    (ok (null (space:stale-entries s)) "its result rests on the note as it is now")))

(deftest a-killed-process-has-sent-what-is-in-the-record
  (testing "after the first of two calls"
    (with-senders (s "s215-send-twice")
      (let ((files nil))
        (setf *after-call* (lambda ()
                             (unless files
                               (setf files (copy-of-files s)))))
        (space:space-write s "owner" :note "Four builds.")
        (settle s)
        (ok (equal '("Four builds. (2)" "Four builds. (1)") *posts*))
        (setf *posts* '())
        (with-open-space (again (space:load-space files))
          (setf *chat* again)
          (ok (eq :gone (board-value again :announced)))
          (settle again)
          (ok (equal '("Four builds. (2)") *posts*) "only the other one")
          (ok (equal "sent" (board-value again :announced)))))))
  (testing "before the call was written down: it is made again, with the same request id"
    (with-senders (s "s215-send")
      (let ((files nil))
        (setf *in-call* (lambda ()
                          (unless files
                            (setf files (copy-of-files s)))))
        (space:space-write s "owner" :note "Four builds.")
        (settle s)
        (with-open-space (again (space:load-space files))
          (setf *chat* again)
          (settle again)
          (ok (equal '("Four builds." "Four builds.") *posts*))
          (ok (= 1 (length (remove-duplicates *request-ids* :test #'equal)))))))))

(deftest a-result-that-does-not-fit-repeats-no-call
  (with-senders (s "s215-send")
    (space:register-expert-function "s215-send" (lambda (note) (send note) 5))
    (space:register-section-schema "s215-text" 'string)
    (space:close-space s)
    (let ((file (merge-pathnames "space.toml" (space:space-directory s))))
      (write-text file (concatenate 'string (uiop:read-file-string file)
                                    (lines "[[section]]" "key = \"s215\""
                                           "schema = \"s215-text\"")
                                    (function-entry "other" "s215-send" '("note") "s215"))))
    (with-open-space (s (space:load-space (space:space-directory s)))
      (setf *chat* s)
      (space:space-write s "owner" :note "Four builds.")
      (settle s)
      (let ((sent (length *posts*)))
        (ok (eq :gone (board-value s :s215)))
        (ok (= sent (length (open-again s))) "it runs again, and is answered from the record")
        (ok (eq :gone (board-value s :s215)))))))

;;; What is due

(deftest a-call-that-is-due-is-made-after-the-opening
  (with-senders (s "s215-send")
    (testing "it never ran"
      (space:space-write s "owner" :note "one")
      (ok (equal '("one") (open-again s))))
    (testing "the input changed before the space was closed"
      (space:space-write s "owner" :note "two")
      (ok (equal '("one" "two") (open-again s))))
    (testing "the call failed"
      (setf *chat-down-p* t)
      (space:space-write s "owner" :note "three")
      (settle s)
      (ok (eq :gone (board-value s :announced)))
      (ok (equal '("one" "two") (open-again s)))
      (setf *chat-down-p* nil)
      (ok (equal '("one" "two" "three") (open-again s)))
      (ok (equal '("one" "two" "three") (open-again s))))
    (testing "the result was withdrawn with the input, which is there again"
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :note))
      (settle s)
      (ok (eq :gone (board-value s :announced)))
      (space:space-write s "owner" :note "three")
      (ok (equal '("one" "two" "three" "three") (open-again s))))))

(deftest what-only-reads-is-asked-again
  (with-senders (s "s215-send")
    (let ((answer nil) (asked 0))
      (space:register-expert-function
       "s215-send"
       (lambda (note)
         (declare (ignore note))
         (or (space:space-call-tool *chat* "announcer" "chat/topic" '()
                                    (lambda (id) (declare (ignore id)) (incf asked) answer)
                                    :effects '(:reads :network))
             (error "no topic yet"))))
      (space:space-write s "owner" :note "one")
      (settle s)
      (setf answer "builds")
      (open-again s)
      (ok (equal "builds" (board-value s :announced)))
      (ok (= 2 asked))
      (open-again s)
      (ok (= 2 asked)))))

;;; Another function, another entry

(deftest another-function-runs-again-when-that-is-said
  (with-senders (s "s215-send")
    (flet ((now (text &rest more)
             (apply #'space:register-expert-function "s215-send"
                    (lambda (note) (send note) text) more)))
      (space:space-write s "owner" :note "one")
      (settle s)
      (now "told")
      (open-again s)
      (ok (equal "sent" (board-value s :announced)) "nobody said so")
      (now "told" :version "2")
      (ok (equal '("one") (open-again s)) "the same call is in the record")
      (ok (equal "told" (board-value s :announced)))
      (space:register-expert-function
       "s215-send" (lambda (note) (send (format nil "~a!" note))) :version "3")
      (ok (equal '("one" "one!") (open-again s)) "another call is made")
      (ok (equal '("one" "one!") (open-again s))))))

(deftest a-function-that-only-computes-runs-again
  (with-senders (s "s215-send")
    (space:register-expert-function "s215-send" #'string-upcase :effects :pure)
    (space:space-write s "owner" :note "one")
    (settle s)
    (space:register-expert-function "s215-send" #'string-capitalize :effects :pure)
    (open-again s)
    (ok (equal "One" (board-value s :announced)))
    (ok (signals (space:register-expert-function "s215-send" #'length :effects :none)
                 'type-error))
    (ok (signals (space:register-expert-function "s215-send" #'length :version 2)
                 'type-error))))

(deftest another-entry-of-the-expert-runs-again
  (with-senders (s "s215-send")
    (space:space-write s "owner" :note "one")
    (settle s)
    (space:close-space s)
    (let* ((file (merge-pathnames "space.toml" (space:space-directory s)))
           (text (uiop:read-file-string file))
           (at (search "s215-send" text)))
      (write-text file (concatenate 'string (subseq text 0 at) "s215-send-twice"
                                    (subseq text (+ at (length "s215-send")))))
      (with-open-space (again (space:load-space (space:space-directory s)))
        (setf *chat* again)
        (settle again)
        (ok (equal '("one (2)" "one (1)" "one") *posts*))))))

;;; Journals of before

(deftest-parametrize an-older-journal-sends-nothing-again
    ((fields) :ids ("before this" "before justifications")
     ('(:computed)) ('(:computed :from)))
  (with-senders (s "s215-send")
    (space:space-write s "owner" :note "one")
    (settle s)
    (apply #'make-older s fields)
    (space:open-space s)
    (settle s)
    (ok (equal '("one") *posts*))
    (testing "and from then on it is known"
      (space:space-write s "owner" :note "two")
      (ok (equal '("one" "two") (open-again s)))
      (make-older s :nothing)
      (space:register-expert-function
       "s215-send" (lambda (note) (send (format nil "~a!" note))) :version "2")
      (space:open-space s)
      (settle s)
      (ok (equal '("two!" "two" "one") *posts*)))))

(deftest an-older-journal-says-what-is-due
  (with-senders (s "s215-send")
    (space:space-write s "owner" :note "one")
    (settle s)
    (space:space-write s "owner" :note "two")
    (make-older s :computed)
    (space:open-space s)
    (settle s)
    (ok (equal '("two" "one") *posts*))))

;;; Drafts

(defun raw-intended (draft)
  (bb:read-section (space:space-board draft) :space/intended))

(defun open-draft-again (space id)
  (space:close-space (space:draft-space space id))
  (let ((draft (space:draft-space space id)))
    (settle draft)
    draft))

(deftest-parametrize a-draft-notes-a-call-once
    ((function older) :ids ("it goes on" "it fails" "it goes on, older" "it fails, older")
     ("s203-announce" nil) ("s215-send" nil) ("s203-announce" t) ("s215-send" t))
  (with-senders (s function)
    (space:space-write s "owner" :note "Four builds.")
    (settle s)
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :note "Five builds.")
      (settle draft)
      (let ((rows (length (raw-intended draft))))
        (ok (equal '("Five builds.") (texts (intended-calls s id))))
        (when older
          (make-older draft :computed :run))
        (ok (= rows (length (raw-intended (open-draft-again s id)))))
        (ok (= rows (length (raw-intended (open-draft-again s id)))))
        (testing "one for another input is noted, also when it was asked for before"
          (let ((draft (space:draft-space s id)))
            (space:space-write draft "claude-win" :note "Six builds.")
            (settle draft)
            (space:space-write draft "claude-win" :note "Five builds.")
            (let ((draft (open-draft-again s id)))
              (ok (= (+ 2 rows) (length (raw-intended draft))))
              (ok (equal '("Five builds." "Six builds." "Five builds.")
                         (texts (intended-calls s id)))))))
        (ok (notany (lambda (call) (getf call :run)) (intended-calls s id)))
        (ok (equal '("Four builds.") *posts*))))))

;;; The other kinds

(defvar *solves* 0)

(defun ensure-counted-backend (&rest more)
  (apply #'space:register-optimize-backend
         "s215-counted"
         (lambda ()
           (make-instance 'moved-backend :by 0 :accuracy 0 :hook (lambda () (incf *solves*))))
         more))

(deftest a-registered-backend-solves-once
  (ensure-counted-backend)
  (setf *solves* 0)
  (with-space-root (root)
    (multiple-value-bind (s dir) (diet-space root :lines '("backend = \"s215-counted\""))
      (flet ((solves-after-opening (&optional (change (constantly nil)))
               (setf *solves* 0)
               (space:close-space (space:find-space (space:space-name s)))
               (with-open-space (again (space:load-space dir))
                 (settle again)
                 (let ((solves *solves*))
                   (funcall change again)
                   solves))))
        (space:open-space s)
        (fill-diet s)
        (settle s)
        (ok (plusp *solves*))
        (ok (zerop (solves-after-opening
                    (lambda (s)
                      (space:space-write s "owner" :need 200)))))
        (ok (plusp (solves-after-opening)) "the need changed")
        (ok (zerop (solves-after-opening)) "reasons are an answer too")
        (ensure-counted-backend :version "2")
        (ok (plusp (solves-after-opening)))
        (ok (zerop (solves-after-opening)))
        (let ((file (merge-pathnames "rules/diet.dl" dir)))
          (write-text file (format nil "~a~%;; another one~%" (uiop:read-file-string file))))
        (ok (plusp (solves-after-opening)) "its rules are another file now")))))

(deftest an-opening-asks-no-checker
  (let ((asked 0))
    (with-space-root (root)
      (unwind-protect
           (with-open-space (s (checked-space root))
             (space:register-section-checker "s5f-short" (lambda (&rest all)
                                                           (declare (ignore all))
                                                           (incf asked)
                                                           t))
             (space:space-write s "owner" :s5f/limit 40)
             (space:space-write s "claude-win" :s5f/note "Please look.")
             (ok (= 1 asked))
             (open-again s)
             (ok (= 1 asked)))
        (ensure-checkers)))))
