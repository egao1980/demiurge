;;;; From the Demiurge checkout, cl-repo ros run --load demos/harness/run.lisp --quit
(require :asdf)
(let ((*standard-output* *error-output*) (*compile-verbose* nil) (*load-verbose* nil))
  (mapc #'asdf:load-system '("demiurge" "event-backend-libuv" "sql-backend-sqlite3"
                             "crypto-backend-ironclad" "json-backend-jzon" "toml-backend-tomlet")))

(defpackage #:demiurge/harness-demo
  (:use #:cl)
  (:local-nicknames (#:ds #:demiurge/space) (#:d #:demiurge)))

(in-package #:demiurge/harness-demo)

(defparameter *source* (asdf:system-relative-pathname "demiurge" "demos/harness/"))

(defun run-turn (harness space request)
  (let* ((updates 0)
         (result (d:run-harness-turn harness space "reviewer" request
                                     :on-event (lambda (event)
                                                 (assert (getf event :turn))
                                                 (incf updates))))
         (text (getf result :text)))
    (assert (plusp updates))
    (assert (search "Ship Friday" text))
    (assert (search "When do we ship?" text))
    (format t "~&~A~%" text)))

(defun demonstrate (root)
  (dolist (file '("space.toml" "review.policy"))
    (uiop:copy-file (merge-pathnames file *source*) (merge-pathnames file root)))
  (let* ((space (ds:open-space (ds:load-space root)))
         (agent (ai-agent-protocol:make-ai-agent
                 :name "reviewer" :backend (llm-protocol:make-mock-llm-backend
                                            :prefix "Native received ")))
         (request (list :prompt "When do we ship?" :projection '(:sections (:plan))
                        :agent agent))
         (child (list "cl-repo" "run" "--quiet" "--" "ros" "+Q" "run" "--load"
                      (uiop:native-namestring (merge-pathnames "child.lisp" *source*)) "--quit")))
    (unwind-protect
         (progn
           (ds:space-write space "reviewer" :plan "Ship Friday")
           (run-turn (make-instance 'd:native-harness) space request)
           (uiop:with-current-directory
               ((truename (merge-pathnames "../../../cl-stack-code/" *source*)))
             (run-turn (make-instance 'd:acp-harness :command child) space request))
           (ds:close-space space)
           (ds:open-space space)
           (let ((turns (d:harness-turns space)))
             (assert (= 2 (length turns)))
             (format t "~&After reopening the space~%")
             (loop for turn in turns for index from 1 do
               (assert (eq :success (getf turn :outcome)))
               (format t "~D. ~A — ~A — ~A~%" index (getf turn :expert)
                       (getf turn :context) (getf turn :outcome)))))
      (ds:close-space space))))

(defun run ()
  (let ((root (merge-pathnames (format nil "harness-demo-~36R/"
                                       (random (expt 36 12) (make-random-state t)))
                               (uiop:temporary-directory))))
    (ensure-directories-exist root)
    (unwind-protect (demonstrate root)
      (uiop:delete-directory-tree root :validate t))))

(run)
