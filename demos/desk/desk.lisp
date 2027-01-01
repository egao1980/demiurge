;;;; The release desk of a small library: every part of Demiurge spaces on one space, doing
;;;; one job. A step does its part of the job and tells it. run.lisp prints what is told,
;;;; record.lisp films it, and tests/integration/ asserts what each step left on the board.

(defpackage #:demiurge/desk
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:collab #:demiurge/collab)
                    (#:console #:demiurge/console)
                    (#:apps #:demiurge/console/wire)
                    (#:bb #:blackboard-protocol)
                    (#:cap #:capability-protocol)
                    (#:agent #:ai-agent-protocol)
                    (#:llm #:llm-protocol)
                    (#:mcp #:mcp-protocol)
                    (#:json #:json-protocol)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:wire #:ui-wire)
                    (#:ws #:ui-wire.ws)
                    (#:tui-wire #:ui-backend-tui/wire)
                    (#:terminal #:tui-backend-terminal))
  (:export ;; a desk
   #:call-with-desk #:desk-space #:desk-terminal #:desk-models-asked #:desk-remembered
   ;; what people and agents do at it
   #:call-tool #:told #:entry #:settle #:screen #:seen #:shows #:click #:open-entry
   #:type-line #:press-enter #:console-here
   ;; the steps, in their order
   #:work
   #:the-desk-opens #:reports-come-in #:one-gate-on-every-way #:work-is-shared
   #:nobody-knows-the-cause #:the-notes-are-drafted #:what-is-remembered
   #:the-desk-closes-overnight #:the-desk-learns #:the-release #:the-record))

(in-package #:demiurge/desk)

(defparameter *source*
  (merge-pathnames "release/" (uiop:pathname-directory-pathname
                               #.(or *compile-file-truename* *load-truename*)))
  "The space directory. It is copied, never opened.")

(defparameter *child*
  (merge-pathnames "child.lisp" (uiop:pathname-directory-pathname
                                 #.(or *compile-file-truename* *load-truename*))))

(defparameter *tokens* '(("owner-token" . "owner") ("win-token" . "claude-win")
                         ("mac-token" . "claude-mac") ("visitor-token" . "visitor"))
  "Who a bearer token stands for. A real one is long and random.")

(defclass desk ()
  ((root :initarg :root :reader desk-root)
   (voice :initarg :voice :reader desk-voice
          :documentation "Called with the desk, who did it, what was done, and lines to show.")
   (space :initform nil :accessor desk-space)
   (store :initform nil :accessor desk-store)
   (wire :initform nil :accessor desk-wire)
   (service :initform nil :accessor desk-service)
   (terminal :initform nil :accessor desk-terminal :documentation "The console of the owner.")
   (remembered :initform '() :accessor desk-remembered
               :documentation "What a step found, for who checks it: a plist.")
   (asked :initform '() :accessor desk-models-asked
          :documentation "The scripted models that were asked, the latest first."))
  (:documentation "One run of the job."))

(defun tell (desk who text &rest lines)
  (funcall (desk-voice desk) desk who text lines))

(defun remember (desk key value)
  (setf (getf (desk-remembered desk) key) value))

;;; What is registered by name: functions, checkers, and the models, which are scripts ---

(defun count-reports (reports)
  (format nil "~d of ~d jobs passed"
          (count "passed" reports :key (lambda (report) (getf report :outcome)) :test #'equal)
          (length reports)))

(defun in-the-log (cause log)
  (if (search cause log)
      t
      (values nil (format nil "the log does not say ~s" cause))))

(defun says-the-cause (notes cause)
  (if (search cause notes)
      t
      (values nil (list :missing cause))))

(defun register-functions ()
  (space:register-expert-function "desk-count" #'count-reports)
  (space:register-section-checker "desk-in-the-log" #'in-the-log)
  (space:register-section-checker "desk-says-the-cause" #'says-the-cause))

(cap:defcapability :fs
    "Files of the release, for an agent in a process of its own."
  (:operation read_text_file ((path t)) :doc "The text of a file." :effect-class '(:reads)))

(defmethod read_text_file ((cap fs-capability) path &key)
  (if (string= path "build.log")
      (uiop:read-file-string (merge-pathnames "build.log" *source*))
      (error "There is no file ~a." path)))

(defvar *changes-looked-up* 0 "How often the tool library/changes really ran.")

(cap:defcapability :library
    "What is known of the library."
  (:operation changes ((version t)) :doc "What is new in a version." :effect-class :pure))

(defmethod changes ((cap library-capability) version &key)
  (incf *changes-looked-up*)
  (format nil "~a: split-path, and a faster search" version))

(defun reply (text)
  (llm:make-llm-response :parts (list (llm:make-llm-text-part :text text))))

(defun writer-model (turns)
  "Looks up what is new, and drafts the notes from that. It forgets to say what was broken,
until it is told to."
  (flet ((asked-for (text)
           (some (lambda (turn) (search text (llm:turn-text turn))) turns)))
    (if (find-if (lambda (part) (typep part 'llm:llm-tool-result-part))
                 (llm:llm-turn-parts (first (last turns))))
        (reply (format nil "textkit 1.4.0: split-path, and a faster search.~@[ Fixed: ~a.~]"
                       (and (asked-for "Say what was fixed")
                            "a backslash is not taken as a separator")))
        (let ((arguments (make-hash-table :test 'equal)))
          (setf (gethash "version" arguments) "1.4.0")
          (llm:make-llm-response
           :finish-reason :tool-calls
           :parts (list (llm:make-llm-tool-call-part :id "call-1" :name "library/changes"
                                                     :arguments arguments)))))))

(defun scribe-model (turns)
  "Condenses what it is shown: the cause, and whether there are notes."
  (let ((prompt (llm:turn-text (first (last turns)))))
    (reply (format nil "1.4.0: ~:[no cause known~;a backslash was no separator on Windows~]; ~
                        notes ~:[to do~;written~]."
                   (search "[cause," prompt) (search "[notes," prompt)))))

(defun make-domain (desk name model &rest options &key catalogue &allow-other-keys)
  "The expert-domain NAME with one agent, whose model is the function MODEL."
  (demiurge:make-expert-domain
   :name name
   :catalogue catalogue
   :ks-set (list (apply #'demiurge:make-agent-ks
                        :name name
                        :agent (agent:make-ai-agent
                                :name name
                                :backend (llm:make-mock-llm-backend
                                          :handler (lambda (backend turns &key &allow-other-keys)
                                                     (declare (ignore backend))
                                                     (push name (desk-models-asked desk))
                                                     (funcall model turns))))
                        (loop for (key value) on options by #'cddr
                              unless (eq key :catalogue) collect key and collect value)))))

(defun catalogue-of (name capability)
  (let ((catalogue (cap:make-capability-catalogue :name name)))
    (cap:register-capability catalogue capability)
    catalogue))

(defun register-domains (desk)
  (demiurge:register-expert
   (make-domain desk "detective" (lambda (turns)
                                   (declare (ignore turns))
                                   (error "The detective's model is in another process."))
                :watch '(:case-file) :prompt-key :case-file :result-key :cause
                :catalogue (catalogue-of :fs (make-instance 'fs-capability))))
  (demiurge:register-expert
   (make-domain desk "writer" #'writer-model
                :watch '(:brief) :prompt-key :brief :result-key :notes
                :projection '(:sections (:status :verdicts :memory/project))
                :catalogue (catalogue-of :library (make-instance 'library-capability))))
  (demiurge:register-expert (make-domain desk "scribe" #'scribe-model)))

(defun unregister-domains ()
  (mapc #'demiurge:unregister-expert '("detective" "writer" "scribe")))

;;; The directory of the space ------------------------------------------------------------

(defun write-registry (path)
  "Where this Lisp has its systems, for the child: it is another process."
  (with-open-file (out path :direction :output)
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (format out "(:source-registry~%~{ (:directory ~s)~%~} :ignore-inherited-configuration)~%"
                (remove-duplicates
                 (loop for name in (asdf:already-loaded-systems)
                       for directory = (asdf:system-source-directory name)
                       when directory collect (uiop:native-namestring directory))
                 :test #'string=))))))

(defun child-command (root)
  (list "ros" "+Q" "run" "--load"
        (substitute #\/ #\\ (uiop:native-namestring (merge-pathnames "child.lisp" root)))
        "--quit"))

(defun copy-space-directory ()
  "The space directory in a fresh temporary directory, with the command of the child."
  (let ((root (merge-pathnames (format nil "demiurge-desk-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("rules/space.policy" "rules/triage.dl" "rules/schedule.dl"
                    "rules/machines.dl" "rules/bids.dl"))
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))
    (uiop:copy-file *child* (merge-pathnames "child.lisp" root))
    (write-registry (merge-pathnames "registry.conf" root))
    (let* ((text (uiop:read-file-string (merge-pathnames "space.toml" *source*)))
           (place (search "[\"@CHILD@\"]" text)))
      (with-open-file (out (merge-pathnames "space.toml" root) :direction :output)
        (format out "~a[~{~s~^, ~}]~a" (subseq text 0 place) (child-command root)
                (subseq text (+ place (length "[\"@CHILD@\"]"))))))
    root))

;;; People and agents ---------------------------------------------------------------------

(defun call-tool (desk member tool &rest arguments)
  "MEMBER calls an MCP tool of the desk over HTTP, as an agent on another machine does.
Returns the structured content, or the text of a result without, and true when it is an
error."
  (let* ((token (car (rassoc member *tokens* :test #'string=)))
         (backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (event-protocol:*event-backend* backend)
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-loop-var (loop)
           (let* ((http-protocol:*http-backend* (http-backend-async:make-async-backend))
                  (client (mcp:mcp-connect
                           :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                           :url (serve:space-service-url (desk-service desk))
                           :headers `(("Authorization" . ,(format nil "Bearer ~a" token)))
                           :probe t))
                  (result (mcp:call-tool client tool (apply #'mcp:json-object arguments))))
             (values (or (gethash "structuredContent" result)
                         (told result "content" 0 "text"))
                     (eq t (gethash "isError" result)))))
      (event-protocol:close-event-loop backend loop))))

(defun told (content &rest path)
  "What PATH, keys and indices, leads to in CONTENT."
  (reduce (lambda (value key)
            (etypecase key
              (string (and (hash-table-p value) (gethash key value)))
              (integer (and (vectorp value) (< key (length value)) (aref value key)))))
          path :initial-value content))

(defun sexp (value)
  (with-standard-io-syntax (let ((*print-readably* nil)) (prin1-to-string value))))

(defun write-over-mcp (desk member key value)
  (call-tool desk member "space" "op" "write" "key" key "value" (sexp value)))

(defun entry (desk key)
  (space:space-read (desk-space desk) "owner" key))

(defun settle (desk)
  "Wait until the experts have nothing left to do."
  (bb:wait-until-idle (space:space-board (desk-space desk)) :timeout 120))

(defstruct seat name view tui)

(defparameter *rows* 66 "The height of a terminal of the desk.")

(defun attach (desk member &key (cols 150) (rows *rows*))
  "The terminal of MEMBER, attached to the console over the wire. It is tall: Home has what
happened last above the items, and the desk has forty of those."
  (let ((view (wire:make-wire-view :class :text :reports t
                                   :token (car (rassoc member *tokens* :test #'string=)))))
    (make-seat :name member :view view
               :tui (terminal:make-headless-tui
                     (tui-wire:make-ui-tui-view
                      view (ws:wire-dial (apps:app-url (desk-wire desk) (desk-space desk) member)))
                     :cols cols :rows rows :mouse t
                     :terminal-backend (make-instance 'terminal-backend-lisp:lisp-backend)))))

(defun leave (seat)
  (terminal:tui-stop (seat-tui seat) :timeout 5))

(defun screen (seat)
  (terminal:tui-screen (seat-tui seat)))

(defun shows (seat text)
  (or (terminal:tui-wait-for (seat-tui seat) text :timeout 30)
      (error "The terminal of ~a does not show ~s:~%~{~a~%~}" (seat-name seat) text
             (screen seat))))

(defun seen (seat text)
  "The line of the terminal that has TEXT."
  (find-if (lambda (line) (search text line)) (screen seat)))

(defun steady-screen (seat)
  "The screen of SEAT once it has not changed for a moment. Entries that arrive move the rows."
  (loop with last = (screen seat)
        repeat 50
        do (sleep 0.2)
           (let ((now (screen seat)))
             (when (equal now last) (return now))
             (setf last now))
        finally (return last)))

(defun click (seat text)
  "The mouse on TEXT, once it is there and stays where it is."
  (shows seat text)
  (loop for line in (steady-screen seat)
        for row from 0
        for col = (search text line)
        when col return (terminal:tui-click (seat-tui seat) (1+ col) row)))

(defun type-line (seat text)
  (terminal:tui-type (seat-tui seat) text))

(defun press-enter (seat)
  (terminal:tui-press (seat-tui seat) :enter))

(defun press-tab (seat)
  (terminal:tui-press (seat-tui seat) :tab))

(defun console-here (desk text)
  "What the console of the owner shows in a terminal of this process, with no wire between:
its lines, once one of them has TEXT."
  (let ((run (ui:make-ui-run (console:make-console (desk-space desk) "owner")
                             (uit:make-ui-tui-backend :cols 150 :rows *rows* :clock :virtual))))
    (ui:ui-run-start run)
    (unwind-protect
         (loop repeat 1000
               do (ui:ui-run-step run)
                  (when (find-if (lambda (line) (search text line)) (uit:ui-tui-screen run))
                    (return (uit:ui-tui-screen run)))
                  (sleep 0.01)
               finally (error "The console here does not show ~s:~%~{~a~%~}" text
                              (uit:ui-tui-screen run)))
      (progn
        (ui:ui-stop run)
        (console:close-console (ui:ui-run-program run))))))

;;; Opening and closing ------------------------------------------------------------------

(defun open-desk (desk)
  "Open the space, with its records of collab, serve it, and sit down at the console."
  (setf (desk-space desk) (space:open-space (space:load-space (desk-root desk)))
        (desk-store desk) (collab:make-space-store (desk-space desk))
        (desk-wire desk) (apps:make-app-wire :agent-access :act)
        (desk-service desk)
        (serve:serve-spaces
         (desk-space desk)
         :port 0 :tokens *tokens* :wires (list (desk-wire desk))
         :tools (list (collab:collab-tool
                       (collab:mount-collab (desk-space desk) (desk-store desk)
                                            :bids '(:farm/bids)))))
        (desk-terminal desk) (attach desk "owner"))
  (shows (desk-terminal desk) "You are owner")
  desk)

(defun close-desk (desk)
  (when (desk-terminal desk)
    (leave (desk-terminal desk))
    (setf (desk-terminal desk) nil))
  (when (desk-service desk)
    (serve:stop-serving-spaces (desk-service desk))
    (setf (desk-service desk) nil))
  (when (desk-space desk)
    (space:close-space (desk-space desk))))

(defun call-with-desk (function &key (voice (constantly nil)))
  "Call FUNCTION with a fresh desk, not opened yet."
  (let ((desk (make-instance 'desk :root (copy-space-directory) :voice voice))
        (*print-pretty* nil))
    (setf *changes-looked-up* 0)
    (register-functions)
    (register-domains desk)
    (unwind-protect (funcall function desk)
      (close-desk desk)
      (unregister-domains)
      ;; on Windows a child that still runs holds a file: that is no reason to fail
      (handler-case (uiop:delete-directory-tree (desk-root desk) :validate t
                                                                 :if-does-not-exist :ignore)
        (error (condition) (warn "~a is left: ~a" (desk-root desk) condition))))))
