;;;; A task that goes to the best bid (docs/SPACE-S10.md). Two agents bid with the
;;;; command line of collab-mcp, an expert by its rules.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/collab" "collab-mcp" "event-backend-libuv" "http-backend-async"
                    "json-backend-jzon" "toml-backend-tomlet" "sql-backend-sqlite3"
                    "crypto-backend-ironclad"))
    (asdf:load-system system)))

(defpackage #:demiurge/collab/bids-demo
  (:use #:cl)
  (:local-nicknames (#:c #:collab-protocol)
                    (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:collab #:demiurge/collab)
                    (#:json #:json-protocol))
  (:export #:run))

(in-package #:demiurge/collab/bids-demo)

(defparameter *source* (merge-pathnames "studio/" (uiop:pathname-directory-pathname *load-truename*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *tokens* '(("token-mac" . "claude-mac") ("token-win" . "claude-win"))
  "Who a bearer token stands for. A real one is long and random.")

(defvar *root* nil "The temporary directory of this run.")
(defvar *space* nil)
(defvar *store* nil)
(defvar *service* nil "The running server.")
(defvar *now* 1000 "The clock of the store, so that every run prints the same.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (let ((*print-pretty* nil))
    (format t "~&   ~?~%" control arguments)))

(defun show-bids (id)
  (let ((task (c:find-task *store* id)))
    (say "| task ~d is ~(~a~)~@[ by ~a~]" id (c:task-state task) (c:task-taker task))
    (dolist (bid (c:task-bids task))
      (say "|   ~a: cost ~a~@[, ready in ~a s~]~@[, offers ~(~{~a ~a~^, ~}~)~]" (c:bid-lane bid)
           (c:bid-cost bid) (and (c:bid-ready-at bid) (- (c:bid-ready-at bid) (c:bid-time bid)))
           (c:bid-offers bid)))))

;;; An agent: the command line of collab-mcp

(defun collab-call (who &rest arguments)
  "Run and print `collab-mcp call` with ARGUMENTS as the agent on WHO. → the answer."
  (let* ((token (format nil "token-~a" who))
         (file (merge-pathnames (format nil "~a.token" token) *root*))
         (status nil))
    (with-open-file (out file :direction :output :if-exists :supersede)
      (format out "~a me~%" token))
    (say "~a$ collab-mcp call ~{~a~^ ~}" who
         (mapcar (lambda (argument)
                   (if (find-if (lambda (char) (find char " {[")) argument)
                       (format nil "'~a'" argument)
                       argument))
                 arguments))
    (let* ((output (with-output-to-string (*standard-output*)
                     (let ((*error-output* (make-broadcast-stream)))
                       (setf status
                             (collab-mcp:main
                              (list* "call" (first arguments)
                                     "--url" (serve:space-service-url *service*)
                                     "--token-file" (uiop:native-namestring file)
                                     (rest arguments)))))))
           (answer (and (plusp (length output)) (json:decode output))))
      (if (zerop status)
          (say "  => exit 0")
          (say "  => exit ~d ~a: ~a" status (gethash "error" answer) (gethash "message" answer)))
      answer)))

(defun why (who id lane)
  "Print the op task-why: what an offer lacks, or the better bid."
  (let ((why (collab-call who "task-why" (format nil "id:=~d" id) (format nil "lane=~a" lane))))
    (loop for unmet across (gethash "unmet" why)
          do (say "     ~a needs ~a, offered ~a" (gethash "key" unmet)
                  (json:encode (gethash "need" unmet)) (json:encode (gethash "offered" unmet))))
    (when (stringp (gethash "lostTo" why))
      (say "     the bid of ~a is better on ~a" (gethash "lostTo" why) (gethash "on" why)))))

;;; The work

(defun let-the-experts-run ()
  (space:run-space *space*))

(defun prices (&rest prices)
  (say "owner writes farm/prices: ~{~{~a for ~a in ~d s~}~^; ~}"
       (loop for (what cost seconds) in prices collect (list cost what seconds)))
  (space:space-write *space* "owner" :farm/prices
                     (loop for (what cost seconds) in prices
                           collect (list :what what :cost cost :seconds seconds)))
  (let-the-experts-run))

(defun a-call-for-bids ()
  (heading 1 "A task asks for bids")
  (c:register-host *store* "farm-1" :os "linux" :offers '(:os "linux" :cores 64))
  (prices '("film" 4 300))
  (collab-call "mac" "task-call" "asker=editor" "what=film"
               "needs:={\"cores\":{\"at-least\":8}}" "by:=[\"cost\",\"ready\"]" "within:=60")
  (let ((answer (collab-call "win" "task-take" "lane=quick" "offers:={\"cores\":32}")))
    (say "     task: ~a, it is not for the first taker" (json:encode (gethash "task" answer)))))

(defun three-bids ()
  (heading 2 "Two agents and an expert bid")
  (let-the-experts-run)
  (say "The expert farm derived farm/bids: ~(~s~)" (space:space-read *space* "owner" :farm/bids))
  (collab-call "win" "task-bid" "id:=1" "lane=laptop" "offers:={\"cores\":4}" "cost:=1" "within:=900")
  (collab-call "mac" "task-bid" "id:=1" "lane=studio-mac" "offers:={\"cores\":12}" "cost:=4" "within:=600")
  (show-bids 1))

(defun the-award ()
  (heading 3 "The rule awards")
  (collab-call "mac" "task-award" "id:=1" "lane=editor")
  (show-bids 1)
  (why "win" 1 "laptop")
  (why "mac" 1 "studio-mac"))

(defun another-price ()
  (heading 4 "A bid follows its reasons")
  (collab-call "mac" "task-call" "asker=editor" "what=still" "by:=[\"cost\"]" "within:=60")
  (prices '("film" 4 300) '("still" 2 20))
  (show-bids 2)
  (prices '("film" 4 300) '("still" 3 20))
  (show-bids 2)
  (prices '("film" 4 300))
  (show-bids 2))

(defun refusals ()
  (heading 5 "Too early, and not for taking")
  (collab-call "win" "task-bid" "id:=2" "lane=laptop" "cost:=1")
  (collab-call "win" "task-award" "id:=2" "lane=laptop")
  (c:post-task *store* "rename the files" "editor")
  (let ((task (handler-bind ((c:task-wants-bids
                               (lambda (condition)
                                 (say "~a" condition)
                                 (say "restart take-next-task")
                                 (c:take-next-task condition))))
                (c:take-task *store* "quick" :id 2))))
    (say "=> task ~d, ~s" (c:task-id task) (c:task-what task))))

(defun the-winner-gives-back ()
  (heading 6 "The winner gives it back")
  (c:release-task *store* 1 "farm")
  (show-bids 1)
  (setf *now* 1060)
  (say "The deadline is over: every lane may ask, and who asks wins nothing by it.")
  (collab-call "win" "task-award" "id:=1" "lane=laptop")
  (show-bids 1))

(defun after-a-restart ()
  (heading 7 "Closed and opened again")
  (show-bids 1)
  (show-bids 2)
  (collab-call "mac" "task-post" "asker=editor" "what=upload")
  (let ((task (gethash "task" (collab-call "win" "task-take" "lane=quick"))))
    (say "     task ~d, ~a, goes to the first taker: ~a"
         (gethash "id" task) (gethash "what" task) (gethash "taker" task))))

;;; The instance

(defun call-with-instance (function)
  "Open the space in *ROOT* with its records, serve it, call FUNCTION."
  (setf *space* (space:open-space (space:load-space *root*))
        *store* (collab:make-space-store *space* :clock (lambda () *now*)))
  (unwind-protect
       (let ((mount (collab:mount-collab *space* *store* :bids '(:farm/bids))))
         (setf *service* (serve:serve-spaces *space* :port 0 :tokens *tokens*
                                                     :tools (list (collab:collab-tool mount))))
         (funcall function))
    (when *service*
      (serve:stop-serving-spaces *service*)
      (setf *service* nil))
    (space:close-space *space*)))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-bids-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy" "rules/bids.dl") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (log-protocol:set-level :error)
  (setf *root* (copy-space-directory))
  (unwind-protect
       (progn
         (say "Space studio at http://127.0.0.1:<port>/mcp, tools space and collab")
         (call-with-instance (lambda ()
                               (a-call-for-bids)
                               (three-bids)
                               (the-award)
                               (another-price)
                               (refusals)
                               (the-winner-gives-back)))
         (call-with-instance #'after-a-restart))
    (uiop:delete-directory-tree *root* :validate t :if-does-not-exist :ignore))
  (format t "~&~%Done.~%"))

(run)
