;;;; Only the ACP wire goes to stdout.
(require :asdf)
(let ((*standard-output* *error-output*) (*compile-verbose* nil) (*load-verbose* nil))
  (asdf:load-system "cl-stack-code/acp"))

(let ((dir (merge-pathnames (format nil "harness-child-~36R/"
                                    (random (expt 36 12) (make-random-state t)))
                            (uiop:temporary-directory))))
  (ensure-directories-exist dir)
  (unwind-protect
       (cl-stack-code/acp:serve-acp
        :input *standard-input* :output *standard-output*
        :cwd dir :user-config-dir dir :data-dir dir :getenv (constantly nil)
        :settings (cl-stack-code:make-settings :model "mock")
        :providers (list (cons "mock" (lambda (model env)
                                        (declare (ignore model env))
                                        (llm-protocol:make-mock-llm-backend :prefix "ACP received ")))))
    (uiop:delete-directory-tree dir :validate t)))
