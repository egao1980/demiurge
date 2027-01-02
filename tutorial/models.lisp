;;;; The models of the tutorial. They are scripts, so that nobody needs a key: each knows what
;;;; docs/TUTORIAL.md asks, and no more. With TUTORIAL_MODEL set a real one is asked instead.

(defpackage #:demiurge-tutorial/models
  (:use #:cl)
  (:local-nicknames (#:llm #:llm-protocol)
                    (#:agent #:ai-agent-protocol)
                    (#:openai #:llm-protocol-openai))
  (:export #:assistant-agent #:writer-agent #:real-model))

(in-package #:demiurge-tutorial/models)

(defun real-model ()
  "The name of the real model to ask, or NIL: the scripts answer."
  (let ((name (uiop:getenv "TUTORIAL_MODEL")))
    (and name (plusp (length name)) name)))

(defun text-response (text)
  (llm:make-llm-response :parts (list (llm:make-llm-text-part :text text))))

(defun call-response (id tool &rest arguments)
  "The model wants TOOL called. ARGUMENTS are names and values."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name value) on arguments by #'cddr
          do (setf (gethash name table) value))
    (llm:make-llm-response
     :finish-reason :tool-calls
     :parts (list (llm:make-llm-tool-call-part :id id :name tool :arguments table)))))

(defun ask-over-http ()
  "The model is asked with the HTTP client of this stack, in every thread."
  (setf http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend
        http-protocol:*http-backend* (http-backend-async:make-async-backend)))

(defun backend (script)
  "The real model, or SCRIPT, a function from the turns to a response."
  (if (real-model)
      ;; the address and the key are read from the environment
      (progn
        (ask-over-http)
        (openai:make-openai-compat-backend :default-model (real-model)))
      (llm:make-mock-llm-backend
       :handler (lambda (backend turns &key &allow-other-keys)
                  (declare (ignore backend))
                  (funcall script turns)))))

;;; The assistant at the foot of the screen -----------------------------------------------

(defparameter *better*
  "When nobody is named for something, say what the person can do about it."
  "What the scripted assistant adds to its own prompt.")

(defun all-text (turns)
  (format nil "~{~a~^~%~}" (mapcar (lambda (turn) (or (llm:turn-text turn) "")) turns)))

(defun assistant-script (turns)
  (let* ((text (all-text turns))
         (end (search "asks ==" text :from-end t))
         (question (if end (subseq text end) text)))
    (flet ((asked (words) (search words question)))
      (text-response
       (cond ((asked "Write the whole prompt again")
              (format nil "~a~%~%~a" demiurge/space:*default-assistant-prompt* *better*))
             ((asked "the kitchen")
              "The plumber. #<helper caller> has that in #<item calls>, because #<item repairs> has a leak in the kitchen.")
             ((asked "the lift")
              (format nil "Nobody yet. #<item calls> says nothing about the lift.~@[ ~a~]"
                      (and (search *better* text :end2 end)
                           "Open #<item calls> and press \"This is wrong...\" to say who it should be.")))
             ((asked "note for the neighbours")
              "The helper writer can do that.
> write-entry errand \"Write a note for the neighbours about the leak in the kitchen.\"")
             (t "I am a script, and know only the questions of the tutorial."))))))

(defun assistant-agent ()
  (agent:make-ai-agent :name "assistant" :backend (backend #'assistant-script)))

;;; The helper that writes ----------------------------------------------------------------

(defparameter *note*
  "Dear neighbours, the kitchen pipe leaks. The plumber is called. The water is off until it is mended.")

(defun writer-script (turns)
  "Reads who the neighbours are, saves a note, and says what it did."
  (let ((results (loop for turn in turns
                       append (remove-if-not #'llm:llm-tool-result-part-p
                                             (llm:llm-turn-parts turn)))))
    (case (length results)
      (0 (call-response "call-1" "papers/read" "name" "neighbours.txt"))
      (1 (call-response "call-2" "papers/save" "name" "door.txt" "text" *note*))
      (t (text-response
          (if (llm:llm-tool-result-part-error-p (first (last results)))
              "I wrote no note: I was not allowed to save it."
              "The note is in papers/door.txt, for the front door."))))))

(defun writer-agent ()
  (agent:make-ai-agent
   :name "writer"
   :backend (backend #'writer-script)
   :instructions "You do small errands for a house. papers/read gives you a paper, for example neighbours.txt. papers/save saves one. Keep to what you were asked, and say at the end in one sentence what you did."))
