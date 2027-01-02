(in-package #:demiurge)

;;; What an optional system adds. It registers a function when it is loaded;
;;; nothing here looks for it or loads it. Points and what their functions take:
;;;
;;;   :profile            keyword arguments of the profile -> deployment-profile
;;;   :llm-backend        an entry of [[llm.catalog]], a plist -> backend
;;;   :document-renderer  document &key stream profile -> text or octets
;;;   :log-backend        keyword arguments of the backend -> backend
;;;   :telemetry-backend  keyword arguments of the backend -> backend
;;;   :mcp-mount          MCP server and expert-domain, called for its effect
;;;   :observer           event &rest arguments, called for its effect

(defvar *extensions* '()
  "((point name) . function designator), in the order of registration.")

(defparameter *extension-systems*
  '(((:profile :corporate) . "demiurge/corporate")
    ((:log-backend :corporate) . "demiurge/corporate")
    ((:telemetry-backend :corporate) . "demiurge/corporate")
    ((:llm-backend :llama-cpp) . "demiurge/llama-cpp")
    ((:document-renderer :markdown) . "demiurge/render")
    ((:document-renderer :pdf) . "demiurge/render"))
  "The system that registers each extension demiurge ships.")

(defun register-extension (point name function)
  "Make FUNCTION the extension NAME of POINT, in place of an earlier one."
  (check-type point keyword)
  (check-type name keyword)
  (check-type function (or function (and symbol (not null))))
  (let* ((key (list point name))
         (known (assoc key *extensions* :test #'equal)))
    (if known
        (setf (cdr known) function)
        (setf *extensions* (append *extensions* (list (cons key function)))))
    name))

(defun find-extension (point name)
  "The function registered as NAME of POINT, or NIL."
  (cdr (assoc (list point name) *extensions* :test #'equal)))

(defun extension-system (point name)
  "The system that registers NAME of POINT, or NIL when demiurge ships none."
  (cdr (assoc (list point name) *extension-systems* :test #'equal)))

(defun require-extension (point name)
  "FIND-EXTENSION, or signal MISSING-SYSTEM, which names the system to load.
RETRY looks again."
  (loop
    (let ((function (find-extension point name)))
      (when function
        (return function))
      (restart-case
          (error 'missing-system
                 :system (extension-system point name)
                 :message (format nil "~(~a ~a~)" point name))
        (retry ()
          :report "Look again, after the system is loaded")))))

(defun call-extensions (point &rest arguments)
  "Call every function of POINT with ARGUMENTS, for their effect."
  (loop for ((of) . function) in *extensions*
        when (eq of point)
          do (apply function arguments)))
