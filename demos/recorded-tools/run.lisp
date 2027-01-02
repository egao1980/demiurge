;;;; Recorded tool calls: a pure tool answered from the record, the others not
;;;; run again. The tools are stubs that count their runs; no model is involved.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/recorded-tools-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)))

(in-package #:demiurge/space/recorded-tools-demo)

(defparameter *source* (uiop:pathname-directory-pathname *load-truename*)
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show-record (calls)
  (dolist (call calls)
    (say "~a  ~12a ~18a ~s~%      => ~:[~s  sha256 ~a~;failed: ~*~*~a~]"
         (or (space:tool-call-effects call) "(nothing declared)")
         (space:tool-call-author call)
         (space:tool-call-tool call)
         (space:tool-call-arguments call)
         (space:tool-call-error call)
         (space:tool-call-result call)
         (let ((hash (space:tool-call-result-hash call)))
           (and hash (concatenate 'string (subseq hash 0 12) "...")))
         (space:tool-call-error call))))

;;; Three tools. Each says when it really runs.

(defvar *runs* 0 "How often a tool really ran.")

(defun ran (tool)
  (incf *runs*)
  (say "[~a runs]" tool))

(defun word-count (s member text)
  "Pure: the answer follows from TEXT alone."
  (space:space-call-tool s member "text/word-count" (list :text text)
                         (lambda (request-id)
                           (declare (ignore request-id))
                           (ran "text/word-count")
                           (length (uiop:split-string text)))
                         :effects :pure))

(defun run-tests (s member system)
  "Runs a program: today's answer need not be tomorrow's."
  (space:space-call-tool s member "ci/run-tests" (list :system system)
                         (lambda (request-id)
                           (declare (ignore request-id))
                           (ran "ci/run-tests")
                           (if (evenp *runs*) "1 failed" "all passed"))
                         :effects :runs))

(defun post (s member text &key request-id fail)
  "Changes the world: it must not happen twice."
  (space:space-call-tool s member "chat/post" (list :text text)
                         (lambda (request-id)
                           (ran "chat/post")
                           (when fail (error "the chat server is down"))
                           (format nil "posted, idempotency key ~a" request-id))
                         :effects '(:writes :network)
                         :request-id request-id))

(defun report (what result replayed-p)
  (say "~a => ~s~:[~; (from the record)~]" what result replayed-p))

(defun call-and-report (what function &rest arguments)
  (multiple-value-bind (result call replayed-p) (apply function arguments)
    (declare (ignore call))
    (report what result replayed-p)))

;;; The work

(defun some-calls (s)
  (call-and-report "worker counts the words" 'word-count s "worker" "to be or not to be")
  (call-and-report "worker runs the tests" 'run-tests s "worker" "demiurge")
  (call-and-report "worker runs them again" 'run-tests s "worker" "demiurge"))

(defun first-run (s)
  (heading 1 "Calls through the space are recorded")
  (some-calls s)
  (say "The record:")
  (show-record (space:space-tool-calls s)))

(defun reopened (s)
  (let ((root (space:space-directory s)))
    (space:close-space s)
    (space:open-space (space:load-space root))))

(defun replayed (s)
  (heading 2 "Closed, opened, and the same work replayed: no tool runs")
  (let ((before *runs*))
    (space:with-tool-replay (s)
      (some-calls s)
      (call-and-report "owner counts the same words" 'word-count s "owner" "to be or not to be"))
    (say "Tools that ran: ~d. Calls in the record: ~d."
         (- *runs* before) (length (space:space-tool-calls s)))))

(defun not-in-the-record (s)
  (heading 3 "What the record does not have")
  (space:with-tool-replay (s)
    (call-and-report "a pure tool, new words" 'word-count s "worker" "something new")
    (handler-case (run-tests s "worker" "another-system")
      (space:tool-call-not-recorded (c) (say "ci/run-tests: ~a" c)))
    (handler-bind ((space:tool-call-not-recorded
                     (lambda (c)
                       (declare (ignore c))
                       (invoke-restart 'use-value "assume it passed"))))
      (say "with the restart USE-VALUE => ~s" (run-tests s "worker" "another-system")))))

(defun once (s)
  (heading 4 "One request id, one effect")
  (call-and-report "post" 'post s "owner" "0.7.0 is out" :request-id "announce-0.7.0")
  (call-and-report "the same request again" 'post s "owner" "0.7.0 is out"
                   :request-id "announce-0.7.0")
  (handler-case (post s "owner" "something else" :request-id "announce-0.7.0")
    (space:tool-request-conflict (c) (say "~a" c))))

(defun failures (s)
  (heading 5 "A failure is recorded too")
  (flet ((attempt ()
           (handler-case (post s "owner" "hello" :request-id "hello-1" :fail t)
             (error (c) (say "~(~a~): ~a" (type-of c) c)))))
    (attempt)
    (attempt)))

(defun the-gate (s)
  (heading 6 "The gate decides each call, in a replay too")
  (space:with-tool-replay (s)
    (handler-case (post s "worker" "0.7.0 is out")
      (space:space-forbidden () (say "worker may not call chat/post")))))

(defun audit (s)
  (heading 7 "Who posted what?")
  (show-record (space:space-tool-calls s :tool "chat/post" :author "owner")))

(defvar *open-space* nil "The space whose chat the expert announcer posts to.")

(space:register-expert-function
 "announce" (lambda (note) (values (post *open-space* "announcer" note))))

(defun announced-once (s)
  "Returns the space as it is open at the end."
  (heading 8 "An expert that posts each note does so once, however often the space is opened")
  (flet ((settle (what)
           (say "~a" what)
           (let ((before *runs*))
             (setf *open-space* s)
             (space:run-space s)
             (say "   posts made: ~d" (- *runs* before)))))
    (space:space-write s "owner" :note "The build is green.")
    (settle "owner writes a note")
    (setf s (reopened s))
    (settle "closed and opened")
    (space:space-write s "owner" :note "0.8.0 is out.")
    (setf s (reopened s))
    (settle "another note, closed before the expert ran, and opened")
    (show-record (space:space-tool-calls s :author "announcer"))
    s))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-recorded-tools-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (let* ((root (copy-space-directory))
         (s (space:open-space (space:load-space root))))
    (unwind-protect
         (progn
           (first-run s)
           (setf s (reopened s))
           (replayed s)
           (not-in-the-record s)
           (once s)
           (failures s)
           (the-gate s)
           (progn
             (audit s)
             (setf s (announced-once s))))
      (space:close-space s)
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
