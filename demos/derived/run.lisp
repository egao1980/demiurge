;;;; Derived sections at work: experts of kind function keep two sections of a
;;;; space current, and no model is involved. See README.md.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/derived-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:bb #:blackboard-protocol)))

(in-package #:demiurge/space/derived-demo)

(defparameter *source* (merge-pathnames "release/" (uiop:pathname-directory-pathname *load-truename*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun say-lines (text)
  (dolist (line (uiop:split-string (string-right-trim '(#\Newline) text)
                                   :separator '(#\Newline)))
    (say "     ~a" (string-right-trim '(#\Return) line))))

(defun show (s &rest keys)
  "Print the sections KEYS as the agent reads them, and who wrote each."
  (dolist (key keys)
    (if (bb:section-bound-p (space:space-board s) key)
        (say "~(~a~) = ~s   (by ~a~@[, derived~*~])" key
             (space:space-read s "claude-win" key) (space:section-author s key)
             (space:section-derived-by s key))
        (say "~(~a~) is not there" key))))

;;; The two functions. They see values, not the board.

(defun progress (checklist)
  "Items start with [x] or [ ]."
  (let ((done (count-if (lambda (item)
                          (cond ((uiop:string-prefix-p "[x] " item) t)
                                ((uiop:string-prefix-p "[ ] " item) nil)
                                (t (error "~s is neither open nor done." item))))
                        checklist)))
    (if (= done (length checklist))
        "done"
        (format nil "~d of ~d" done (length checklist)))))

(defun headline (version progress)
  (if (string= progress "done")
      (format nil "~a is ready." version)
      (format nil "~a is not ready: ~a." version progress)))

;;; The work

(defun write-checklist (s member &rest items)
  (say "~a writes checklist ~s" member items)
  (space:space-write s member :checklist items)
  (space:run-space s))

(defun follow-the-inputs (s)
  (heading 1 "The derived sections follow their inputs")
  (dolist (derived (getf (space:space-read s "owner" :space/manifest) :derived))
    (destructuring-bind (&key section by from) derived
      (say "space/manifest: ~a is derived by ~a from ~{~a~^, ~}" section by from)))
  (space:space-write s "owner" :version "0.6.0")
  (write-checklist s "owner" "[x] tests" "[ ] docs" "[ ] demo")
  (show s :progress :headline)
  (write-checklist s "claude-win" "[x] tests" "[x] docs" "[ ] demo")
  (show s :progress :headline))

(defun only-the-function-writes (s)
  (heading 2 "Nobody writes a derived section, the owner neither")
  (say "owner writes headline \"0.6.0 is ready.\"")
  (handler-case (space:space-write s "owner" :headline "0.6.0 is ready.")
    (space:space-forbidden (c)
      (say "=> ~(~a~)" (type-of c))
      (say-lines (space:space-forbidden-explanation c))))
  (show s :headline))

(defun a-failure-leaves-nothing-stale (s)
  (heading 3 "A function that fails withdraws its section, and what rests on it")
  (write-checklist s "claude-win" "[x] tests" "[x] docs" "demo?")
  (show s :progress :headline)
  (say "on the board's error log: ~a"
       (getf (first (bb:blackboard-errors (space:space-board s))) :condition))
  (write-checklist s "claude-win" "[x] tests" "[x] docs" "[x] demo")
  (show s :progress :headline))

(defun reopened (root s)
  (heading 4 "A change made just before closing is caught up with after opening")
  (space:space-write s "owner" :version "0.7.0")
  (say "owner writes version \"0.7.0\"; the space is closed before its experts run")
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    (show again :headline)
    (space:run-space again)
    (show again :headline)
    again))

(defun append-to-manifest (root &rest lines)
  (with-open-file (out (merge-pathnames "space.toml" root)
                       :direction :output :if-exists :append)
    (format out "~%~{~a~%~}" lines)))

(defun an-unknown-kind (root)
  (heading 5 "The kind of an expert counts: an unknown one is an error with a restart")
  (append-to-manifest root "[[expert]]" "name = \"oracle\"" "kind = \"oracle\"")
  (handler-bind ((space:unknown-expert-kind
                   (lambda (c)
                     (say "=> ~(~a~)" (type-of c))
                     (say-lines (princ-to-string c))
                     (say "   restart skip-expert: ~a" (find-restart 'space:skip-expert c))
                     (invoke-restart 'space:skip-expert))))
    (let ((s (space:open-space (space:load-space root))))
      (say "open, with the experts ~{~a~^, ~}" (space:space-running-experts s))
      (space:close-space s))))

(defun a-cycle (root)
  (heading 6 "Sections derived from each other in a circle are refused at load")
  (append-to-manifest root
                      "[[expert]]" "name = \"versioner\"" "kind = \"function\""
                      "roles = [\"formula\"]" "function = \"progress\""
                      "watch = [\"headline\"]" "section = \"version\"")
  (handler-case (space:load-space root)
    (space:space-manifest-error (c)
      (say "=> ~(~a~)" (type-of c))
      (let ((report (princ-to-string c)))
        ;; without the temporary directory in front
        (say-lines (subseq report (or (search "derived sections" report) 0)))))))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-derived-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (space:register-section-schema "checklist" '(list string))
  (space:register-expert-function "progress" 'progress :effects :pure)
  (space:register-expert-function "headline" 'headline :effects :pure)
  (let ((root (copy-space-directory))
        (s nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (follow-the-inputs s)
           (only-the-function-writes s)
           (a-failure-leaves-nothing-stale s)
           (setf s (reopened root s))
           (space:close-space s)
           (an-unknown-kind root)
           (a-cycle root))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
