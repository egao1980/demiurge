(in-package #:demiurge/images/tests)

;;; A person's image, and the instance itself (docs/IMAGES.md, sections 3 and 5).

(defun shown (answer)
  "The first value of the evaluation ANSWER, or what stopped it."
  (if (typep answer 'repl:debugger-state)
      (repl:debugger-state-condition answer)
      (first (repl:eval-result-values answer))))

(defun restart-named (state name)
  (find name (repl:debugger-state-restarts state) :key #'repl:restart-info-name :test #'equal))

(defun process-text (pid)
  "The command line and the environment of the process PID, as ps shows them to its owner."
  (if (uiop:os-windows-p)
      ""
      (nth-value 1 (pp:run (list "ps" "eww" "-o" "command=" "-p" (princ-to-string pid))
                           :output :string :error-output nil))))

(defun journal-text (space)
  (prin1-to-string (space:space-changes space)))

(deftest the-image-of-a-person
  (with-images (s :directory directory :rules "(permit :id adas :action start-image :resource \"repl/*\" :when (member ada))")
    (space:space-write s "owner" "report" "from the owner")
    (let* ((place (images:start-person-image s "ada" "repl/ada"))
           (image (images:person-image-image place))
           (pid (images:image-pid image)))
      (flet ((typed (form) (shown (images:evaluate place form))))
        (testing "it is in the space as ada"
          (ok (equal "\"ada\"" (typed "*me*")))
          (ok (equal (format nil "#<space ~a as ada>" (space:space-name s)) (typed "*space*")))
          (ok (equal "\"from the owner\"" (typed "(space-read *space* *me* \"report\")"))))
        (testing "a write the gate refuses stops there, with restarts"
          (let ((state (images:evaluate place "(write-item \"mine\" \"report\")")))
            (ok (typep state 'repl:debugger-state))
            (ok (search "You may not write report." (repl:debugger-state-condition state)))
            (ok (restart-named state "RETRY"))
            (ok (equal ":GIVEN" (shown (images:pick-restart place state
                                                            (restart-named state "USE-VALUE")
                                                            ":given")))))
          (ok (equal "from the owner" (space:space-read s "owner" "report"))))
        (testing "it asks as nobody else"
          (let ((state (images:evaluate place "(space-write *space* \"owner\" \"report\" \"x\")")))
            (ok (search "asks as ada" (repl:debugger-state-condition state)))
            (images:pick-restart place state (first (last (repl:debugger-state-restarts state))))))
        (testing "the open item"
          (images:select-item place "report")
          (ok (equal "#<item report>" (typed "*item*")))
          (images:select-item place nil)
          (ok (equal "NIL" (typed "*item*"))))
        (testing "demiurge is not in it"
          (ok (equal "NIL" (typed "(find-package :demiurge/space)"))))
        (testing "what was typed did not happen here"
          (typed "(defpackage only-there-6c3f)")
          (ok (null (find-package "ONLY-THERE-6C3F"))))
        (testing "it was not told where the space is"
          (ng (search (namestring directory) (process-text pid))))
        (testing "one of a name"
          (ok (signals (images:start-person-image s "ada" "repl/ada") 'images:image-exists))
          (ok (images:image-alive-p image))))
      (testing "it ends with the space"
        (space:close-space s)
        (ng (pp:pid-alive-p pid))
        (ok (null (images:place-connection place)))))))

#+sbcl
(deftest the-token-goes-to-the-image-only
  ;; the real token, caught where it is made, and looked for in all that is kept
  (with-images (s :directory directory)
    (let ((token nil)
          (printed (make-string-output-stream)))
      (sb-int:encapsulate 'serve:serve-member 'caught
                          (lambda (function &rest arguments)
                            (multiple-value-bind (service made) (apply function arguments)
                              (setf token made)
                              (values service made))))
      (let* ((place (unwind-protect
                         (let ((*standard-output* printed) (*error-output* printed)
                               (*trace-output* printed))
                           (images:start-person-image s "owner" "repl/owner"))
                      (sb-int:unencapsulate 'serve:serve-member 'caught)))
             (image (images:person-image-image place)))
        (ok (<= 40 (length token)))
        (ok (equal "T" (shown (images:evaluate
                               place (format nil "(progn (join-space :url \"~a\" :token \"~a\") t)"
                                             (serve:space-service-url
                                              (images:person-image-service place))
                                             token))))
            "it is the one the image uses")
        (loop repeat 3 do (images:evaluate place "nil"))
        (loop for (where text)
                in (list (list "its command line and environment"
                               (process-text (images:image-pid image)))
                         (list "its log" (images:image-log image))
                         (list "what the instance printed" (get-output-stream-string printed))
                         (list "the journal" (journal-text s))
                         (list "what the REPL remembers"
                               (shown (images:evaluate
                                       place "(list + ++ +++ - * ** *** / // ///)"))))
              do (ng (search token text) where))
        (dolist (file (append (uiop:directory* (merge-pathnames "**/*.*" directory))
                              (uiop:directory* (merge-pathnames "../units/**/*.*" directory))))
          (when (and (pathname-name file) (uiop:file-exists-p file))
            (ng (search token (uiop:read-file-string file :external-format :latin-1))
                (namestring file))))
        (images:stop-person-image place)
        (ok (null (images:space-images s)))))))

(deftest who-gets-no-image
  (with-images (s :rules "(permit :id all :action start-image :resource \"*\")")
    (ok (equal "repl-image-is-for-persons"
               (refused (lambda () (images:start-person-image s "claude" "repl/claude")))))
    (ok (equal "remote-image-is-named"
               (refused (lambda () (images:start-person-image s "owner" "repl/owner"
                                                              :resource "repl/remote")))))
    (ok (null (units)))))

;;; The instance

(defvar *touched* nil "What the evaluations in the instance leave here.")

(defun evaluations (space)
  (loop for change in (space:space-changes space)
        when (string-equal "space/evaluation" (symbol-name (getf change :key)))
          collect (list (getf (getf change :value) :who) (getf (getf change :value) :form))))

(deftest nobody-attaches-to-the-instance-by-default
  (with-images (s)
    (dolist (member '("owner" "ada" "claude"))
      (ok (signals (images:attach-instance s member) 'space:space-forbidden)))
    (ok (null (evaluations s))))
  (with-images (s :rules "(permit :id attach :action attach-instance :resource \"instance\")")
    (ok (equal "instance-is-for-persons"
               (refused (lambda () (images:attach-instance s "claude")))))
    (ok (equal "instance-is-named"
               (refused (lambda () (images:attach-instance s "owner"
                                                           :resource "instance/remote")))))
    (ok (null (evaluations s)))))

(deftest the-instance-records-first
  (setf *touched* nil)
  (with-images (s :rules "(permit :id attach :action attach-instance :resource \"instance\" :when (member owner))")
    (let ((link (images:attach-instance s "owner")))
      (unwind-protect
           (progn
             (ok (equal "42" (shown (images:evaluate link "(setf demiurge/images/tests::*touched* 42)"))))
             (ok (eql 42 *touched*) "it is this image")
             (let ((state (images:evaluate link "(restart-case (error \"here\") (go-on () 7))")))
               (ok (equal "7" (shown (images:pick-restart link state
                                                          (restart-named state "GO-ON"))))))
             (ok (equal '(("owner" ";; attached to the instance")
                          ("owner" "(setf demiurge/images/tests::*touched* 42)")
                          ("owner" "(restart-case (error \"here\") (go-on () 7))")
                          ("owner" ";; restart GO-ON"))
                        (evaluations s)))
             (testing "a rule that changed decides"
               (space:accept-policy s (policy:parse-policy
                                       '(policy:defpolicy "later" ()
                                         (forbid :id "no-more" :action "attach-instance")
                                         (permit :id "rest"))))
               (ok (signals (images:evaluate link "(setf demiurge/images/tests::*touched* :no)")
                            'space:space-forbidden))
               (ok (eql 42 *touched*)))
             (testing "what cannot be written down does not run"
               (space:close-space s)
               (ok (signals (images:evaluate link "(setf demiurge/images/tests::*touched* :no)")
                            'error))
               (ok (eql 42 *touched*))))
        (images:detach-instance link)))))

(defun thread-names ()
  (mapcar #'bt2:thread-name (bt2:all-threads)))

(deftest attaching-makes-no-thread-to-kill
  ;; a thread of the instance that is killed can end the instance (egao1980/cl-stack#464)
  (with-images (s :rules "(permit :id attach :action attach-instance :resource \"instance\" :when (member owner))")
    (let* ((terminal (make-string-output-stream))
           (before (thread-names))
           (link (let ((*standard-output* terminal) (*error-output* terminal))
                   (images:attach-instance s "owner")))
           (extra (set-difference (thread-names) before :test #'equal)))
      (ok (member "demiurge instance REPL" extra :test #'equal))
      (ng (find-if (lambda (name)
                     (or (search "slynk" name :test #'char-equal)
                         (member name '("control-thread" "reader-thread") :test #'equal)))
                   extra)
          "Slynk started none")
      (testing "what is evaluated can be interrupted"
        (let* ((state nil)
               (thread (bt2:make-thread
                        (lambda () (setf state (images:evaluate link "(loop (sleep 0.05))"))))))
          (sleep 1)
          (images:interrupt link)
          (bt2:join-thread thread)
          (ok (search "Interrupted." (repl:debugger-state-condition state)))
          (ok (typep (images:pick-restart
                      link state (find-if (lambda (restart)
                                            (search "ABORT" (repl:restart-info-name restart)))
                                          (repl:debugger-state-restarts state)))
                     'repl:eval-result)))
        (ok (equal "3" (shown (images:evaluate link "(+ 1 2)")))))
      (images:detach-instance link)
      (ng (member "demiurge instance REPL" (thread-names) :test #'equal) "it ended by itself")
      (ok (equal "" (get-output-stream-string terminal)) "and nothing was printed"))))
