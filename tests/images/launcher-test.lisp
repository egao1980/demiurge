(in-package #:demiurge/images/tests)

;;; The image launcher (docs/IMAGES.md, sections 1 and 2). Refusals first: they start nothing.

(defparameter *manifest*
  "[space]
name = \"~a\"
description = \"Images beside the instance.\"

[[member]]
name = \"owner\"
kind = \"person\"
roles = [\"owner\"]

[[member]]
name = \"ada\"
kind = \"person\"
roles = [\"reader\"]

[[member]]
name = \"claude\"
kind = \"agent\"
roles = [\"owner\"]

[[section]]
key = \"report\"

[policy]
rules = \"rules/space.policy\"
")

(defparameter *rules*
  "(permit :id owner :when (role owner))
   (permit :id readers :action read :when (role reader))")

(defvar *count* 0)

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :external-format :utf-8)
    (write-string text out)))

(defun call-with-images (function rules)
  "Call FUNCTION with an open space and its directory. The images of the test have a
supervisor of their own, and none is left at the end: that is checked."
  (let* ((name (format nil "images-~36r-~d" (random (expt 36 6) (make-random-state t))
                       (incf *count*)))
         (root (uiop:ensure-directory-pathname
                (merge-pathnames name (uiop:temporary-directory))))
         (directory (merge-pathnames "space/" root))
         (images:*image-supervisor*
           (sup:make-supervisor
            :state-directory (ensure-directories-exist (merge-pathnames "units/" root))))
         (pids '()))
    (write-text (merge-pathnames "space.toml" directory) (format nil *manifest* name))
    (write-text (merge-pathnames "rules/space.policy" directory)
                (format nil "(defpolicy operator () ~a ~@[~a~] (default (forbid :id no-operator-rule)))"
                        *rules* rules))
    (unwind-protect
         (let ((space (space:open-space (space:load-space directory))))
           (unwind-protect (funcall function space directory)
             (when (space:space-open-p space) (space:close-space space))
             (setf pids (mapcar #'sup:unit-pid (sup:supervisor-units images:*image-supervisor*)))))
      (sup:shutdown-supervisor images:*image-supervisor*)
      (uiop:delete-directory-tree root :validate (lambda (path)
                                                   (search name (namestring path)))))
    (ok (notany #'pp:pid-alive-p (remove nil pids)) "no image is left")))

(defmacro with-images ((space &key (directory (gensym "DIRECTORY")) rules) &body body)
  `(call-with-images (lambda (,space ,directory) (declare (ignorable ,directory)) ,@body)
                     ,rules))

(defun units ()
  (sup:supervisor-units images:*image-supervisor*))

(defun refused (function)
  "The name of the rule that refused, or what FUNCTION returned."
  (handler-case (funcall function)
    (space:space-forbidden (condition)
      (policy:policy-rule-id
       (policy:decision-rule (space:space-forbidden-decision condition))))))

(defun start (space member resource &rest options)
  (apply #'images:start-space-image space (format nil "~a/~a" resource member)
         :member member :resource resource options))

;;; Where images may run

(deftest a-policy-that-forbids-images
  (with-images (s :rules "(forbid :id no-images :action start-image)")
    (ok (equal "no-images" (refused (lambda () (start s "owner" "repl/here")))))
    (ok (null (units)) "nothing was started"))
  (with-images (s)
    (ok (equal "no-operator-rule" (refused (lambda () (start s "ada" "repl/here")))))
    (ok (null (units)))))

(deftest a-repl-image-is-for-persons
  (with-images (s :rules "(permit :id all :action start-image)
                          (permit :id far :action start-image :resource \"repl/remote\")")
    (dolist (resource '("repl/here" "repl/remote"))
      (ok (equal "repl-image-is-for-persons"
                 (refused (lambda () (start s "claude" resource))))))
    (ok (null (units)))))

(defun effect (space member action resource)
  (policy:decision-effect (space:space-request space member action resource)))

(deftest a-remote-image-has-to-be-named
  (testing "the owner may do everything, and not this"
    (with-images (s :rules "(permit :id images :action start-image)
                            (permit :id remotes :resource \"repl/remote\")")
      (ok (eq :permit (effect s "owner" "start-image" "repl/here")))
      (ok (equal "remote-image-is-named"
                 (refused (lambda () (start s "owner" "repl/remote")))))
      (ok (null (units)))))
  (testing "a rule that names it is for whom it says"
    (with-images (s :rules "(permit :id far :action start-image :resource \"repl/remote\" :when (member owner))")
      (ok (eq :permit (effect s "owner" "start-image" "repl/remote")))
      (ok (eq :forbid (effect s "ada" "start-image" "repl/remote")))
      (ok (eq :forbid (effect s "claude" "start-image" "repl/remote")))))
  (testing "to ask is to name it"
    (with-images (s :rules "(ask :id far :action start-image :resource (:exact \"repl/remote\") :when (member owner))")
      (ok (eq :ask (effect s "owner" "start-image" "repl/remote")))
      (ok (signals (start s "owner" "repl/remote") 'space:space-approval-required))
      (ok (null (units)))))
  (testing "a forbid still wins"
    (with-images (s :rules "(permit :id far :action start-image :resource \"repl/remote\")
                            (forbid :id not-far :action start-image :resource \"repl/remote\" :when (member owner))")
      (ok (eq :forbid (effect s "owner" "start-image" "repl/remote"))))))

(deftest the-instance-has-to-be-named
  (with-images (s)
    (ok (eq :forbid (effect s "owner" "attach-instance" "instance")) "nobody by default"))
  (with-images (s :rules "(permit :id attach :action attach-instance :resource \"instance\")")
    (ok (eq :permit (effect s "owner" "attach-instance" "instance")))
    (ok (eq :permit (effect s "ada" "attach-instance" "instance")))
    (ok (eq :forbid (effect s "claude" "attach-instance" "instance")) "never an agent")
    (ok (eq :forbid (effect s "owner" "attach-instance" "instance/remote")))))

(deftest what-is-not-started
  (let ((closed nil))
    (with-images (s :directory directory)
      (setf closed s)
      (testing "in the directory of the space"
        (ensure-directories-exist (merge-pathnames "rules/" directory))
        (dolist (place (list directory (merge-pathnames "rules/" directory)))
          (ok (signals (start s "owner" "repl/here" :directory place) 'images:image-error))))
      (testing "under a lock that is not there, or is in that directory"
        (ok (signals (start s "owner" "repl/here" :lock #p"/no/such/cl-repo.lock")
                     'error))
        (write-text (merge-pathnames "cl-repo.lock" directory) "()")
        (ok (signals (start s "owner" "repl/here"
                            :lock (merge-pathnames "cl-repo.lock" directory))
                     'images:image-error)))
      (ok (null (units)))
      (testing "a command that is not there"
        (let ((condition (handler-case (start s "owner" "repl/here"
                                              :command '("no-such-lisp-6c3f"))
                           (images:image-did-not-start (condition) condition))))
          (ok (typep condition 'images:image-did-not-start))
          (ok (search "no-such-lisp-6c3f" (princ-to-string condition))))
        (ok (signals (start s "owner" "worker/a" :talk :calls :command '("no-such-lisp-6c3f"))
                     'images:image-did-not-start))
        (ok (null (images:space-images s)))))
    (ok (signals (start closed "owner" "repl/here") 'space:space-not-open))))

(deftest secrets-stay-with-the-instance
  (let ((names '("DEMIURGE_TEST_6C3F" "SOME_API_KEY_6C3F" "A_TOKEN_6C3F" "PLAIN_6C3F")))
    (unwind-protect
         (with-images (s)
           (dolist (name names) (setf (pp:environment-variable name) "seen"))
           (let* ((image (start s "owner" "worker/env" :talk :calls
                                :forms (list (format nil "(progn (prin1 (mapcar #'uiop:getenv '~s)) (terpri) (finish-output))"
                                                     names))))
                  (answer (read-line (images:image-channel image))))
             (ok (equal "(NIL NIL NIL \"seen\")" answer))))
      (mapc #'pp:unset-environment-variable names))))

;;; A worker

(deftest an-image-that-answers-calls
  (with-images (s)
    (let ((image (start s "owner" "worker/echo" :talk :calls :memory 512 :systems '("alexandria")
                        :forms '("(loop for form = (read *standard-input* nil :end)
                                        until (eq form :end)
                                        do (print (funcall (intern \"IOTA\" :alexandria) form))
                                           (finish-output))"))))
      (multiple-value-bind (from to) (images:image-channel image)
        (format to "3~%")
        (finish-output to)
        (ok (equal '(0 1 2) (read from)))
        (ok (equal (list image) (images:space-images s)))
        (ok (equal "owner" (images:image-member image)))
        (testing "it is one of its name"
          (ok (signals (start s "owner" "worker/echo" :talk :calls) 'images:image-exists))
          (ok (eq image (handler-bind ((images:image-exists
                                         (lambda (condition)
                                           (declare (ignore condition))
                                           (invoke-restart 'images:use-existing))))
                          (start s "owner" "worker/echo" :talk :calls)))))
        (testing "and ends when its input does"
          (close to)
          (ok (eql 0 (progn (sup:wait-unit (images:image-unit image) :timeout 30)
                            (sup:unit-exit-code (images:image-unit image)))))
          (ok (null (images:space-images s))))))))

;;; A REPL image

(defun value (image form)
  (first (repl:eval-result-values (repl:repl-eval (images:image-connection image) form))))

(defun listening (pid)
  "The lines lsof prints for the ports the process PID listens on; NIL with no lsof."
  (when (pp:find-program "lsof")
    (multiple-value-bind (code output)
        (pp:run (list "lsof" "-nP" "-a" "-p" (princ-to-string pid) "-iTCP" "-sTCP:LISTEN" "-Fn")
                :output :string :error-output nil)
      (declare (ignore code))
      (remove-if-not (lambda (line) (uiop:string-prefix-p "n" line))
                     (uiop:split-string output :separator '(#\Newline))))))

(deftest a-repl-image
  (with-images (s :directory directory)
    (let ((image (start s "owner" "repl/here" :systems '("alexandria"))))
      (ok (equal "(0 1 2)" (value image "(alexandria:iota 3)")))
      (testing "what is defined in it is not here"
        (value image "(defparameter cl-user::*only-there-6c3f* 42)")
        (ok (equal "42" (value image "cl-user::*only-there-6c3f*")))
        (ng (boundp (intern "*ONLY-THERE-6C3F*" :cl-user)))
        (ok (pp:pid-alive-p (images:image-pid image))))
      (testing "nobody else can talk to it"
        (ok (null (repl:repl-close-listener (images:image-connection image))))
        (ok (null (listening (images:image-pid image)))))
      (testing "it was not told of the space"
        (let ((told (format nil "~{~a ~} ~a" (sup:unit-command (images:image-unit image))
                            (value image "(list *default-pathname-defaults* (uiop:getcwd) (uiop:getenv \"PWD\"))"))))
          (ng (search (namestring directory) told))
          (ng (search (space:space-name s) told))))
      (testing "an error stops it there and not here"
        (ok (typep (repl:repl-eval (images:image-connection image) "(error \"there\")")
                   'repl:debugger-state)))
      (testing "it ends with its space"
        (let ((pid (images:image-pid image)))
          (space:close-space s)
          (ng (images:image-alive-p image))
          (ng (pp:pid-alive-p pid)))))))

(deftest a-system-that-does-not-load
  (with-images (s)
    (let ((condition (handler-case (start s "owner" "repl/here" :systems '("alexandria")
                                                                :forms '("(asdf:load-system \"no-such-system-6c3f\")"))
                       (images:image-did-not-start (condition) condition))))
      (ok (search "no-such-system-6c3f" (princ-to-string condition))))
    (ok (null (images:space-images s)))
    (ok (notany #'sup:unit-live-p (units)) "its process is gone")
    (testing "and the name is free again"
      (let ((image (start s "owner" "repl/here")))
        (ok (equal "2" (value image "(+ 1 1)")))
        (images:stop-space-image image)
        (ng (images:image-alive-p image))
        (ok (null (images:space-images s)))))))
