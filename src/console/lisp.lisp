(in-package #:demiurge/console)

;;; The Lisp console (docs/IMAGES.md, sections 3 to 5): a pane with a REPL on an image of the
;;; person's own, or, where an operator rule says so, on the instance itself. What is typed
;;; is evaluated by repl-protocol in that image: nothing here reads or evaluates a form.

;;; Who may, as rules

(defparameter *lisp-rules*
  '((rule lisp (:offer :lisp) :- (not (:in-page)) (:me :person) (:may :start-image)
          (not (:watched)))
    (rule instance (:offer :instance)
          :- (not (:in-page)) (:me :person) (:may :attach-instance) (not (:watched))))
  "As *ATTENTION-RULES*. Facts: (:in-page), when a browser shows the console; (:me :person); (:may
action), what the gate lets the member do at once or after asking; (:watched), when somebody
else can look at the window.")

(defun image-resource (console)
  (if (console-remote-p console) "repl/remote" "repl/here"))

(defun instance-resource (console)
  (if (console-remote-p console) "instance/remote" "instance"))

(defun watched-p (console run model)
  "Can anybody but the person of CONSOLE look at the window of RUN? An agent that may read it,
however little, can read all of it (egao1980/ui-protocol), and so can another member's view."
  (or (and run (not (eq :none (ui:ui-run-agent-access run))))
      (notevery (lambda (principal)
                  (and (eq :person (first principal))
                       (equal (console-member console) (principal-member console principal))))
                (model-here model))))

(defun gate-words (space member action resource &optional arguments)
  "Why the gate does not let MEMBER do ACTION on RESOURCE, in words and in the policy's."
  (handler-case (progn (space:require-space-permission space member action resource
                                                       :arguments arguments)
                  nil)
    (space:space-forbidden (condition)
      (values (refusal-text space condition) (princ-to-string condition)))))

(defun lisp-offer (console model what)
  "Is WHAT, :LISP or :INSTANCE, for the person of CONSOLE now? Returns true; or NIL, why not in
words, and the same in the program's terms."
  (let* ((space (console-space console))
         (member (console-member console))
         (requests (list (list :start-image "start-image" (image-resource console))
                         (list :attach-instance "attach-instance" (instance-resource console))))
         (program (logic:make-program
                   :backend (datalog:make-datalog-backend)
                   :rules (mapcar #'parse-attention-rule *lisp-rules*)
                   :facts (append
                           (when (person-p (manifest-member space member)) '((:me :person)))
                           (when (watched-p console (console-run console) model) '((:watched)))
                           (when (console-in-page-p console) '((:in-page)))
                           (loop for (name action resource) in requests
                                 when (may-p space member action resource)
                                   collect `(:may ,name)))))
         (answer (logic:explain program `(:offer ,what))))
    (if (typep answer 'logic:proof)
        t
        (let* ((reason (first (logic:why-not-reasons answer)))
               (literal (logic:reason-literal reason))
               (exact (format nil "the rule ~a needs ~(~s~)"
                              (logic:rule-name (logic:reason-rule reason)) literal)))
          (cond ((console-in-page-p console)
                 (values nil "The Lisp console is not in the browser yet. Use a terminal." exact))
                ((eq :me (first literal)) (values nil "Only a person has a Lisp console." exact))
                ((eq :may (first literal))
                 (destructuring-bind (action resource) (rest (assoc (second literal) requests))
                   (multiple-value-bind (words terms)
                       (gate-words space member action resource)
                     (values nil words terms))))
                (t (values nil "Somebody else can look at this window. Your Lisp stays closed while they can."
                           exact)))))))

(defmethod ui:ui-refusal-text ((reason (eql :not-your-lisp)) because run)
  (declare (ignore because run))
  "not-your-lisp: the Lisp console is for the person of this console")

(defun require-own-lisp (console)
  "Each message of the pane comes from the person whose console it is, and from nobody else."
  (unless (and (eq :person (first ui:*ui-event-principal*))
               (equal (console-member console)
                      (principal-member console ui:*ui-event-principal*)))
    (ui:ui-refuse :not-your-lisp)))

;;; What was typed and what came of it

(defstruct lisp-entry
  "A form and its answer. PLACE: :OWN or :INSTANCE. STATE: :RUNNING, :DONE, :STOPPED (it waits
for a restart) or :FAILED. LINES: what it printed and returned, strings, and EXACT: the same
for who wants the program's terms. ANSWER: repl-protocol's. VIEW: the inspector's, DEPTH steps
into the value."
  id place form (state :running) lines exact answer view (depth 0))

(defparameter *entry-lines* 30 "The pane shows so many lines of an answer.")
(defparameter *kept-entries* 50 "The pane remembers so many forms.")

(defun text-lines (text &optional (prefix ""))
  (when (and text (string/= "" text))
    (loop for line in (uiop:split-string (string-right-trim '(#\Newline #\Return #\Space) text)
                                         :separator '(#\Newline))
          for first = t then nil
          collect (format nil "~a~a" (if first prefix (make-string (length prefix)
                                                                   :initial-element #\Space))
                          line))))

(defun shorten (lines)
  (if (<= (length lines) *entry-lines*)
      lines
      (append (subseq lines 0 *entry-lines*)
              (list (format nil "... and ~d lines more." (- (length lines) *entry-lines*))))))

(defun abort-p (restart)
  (and (search "ABORT" (string (repl:restart-info-name restart))) t))

(defun entry-answered (entry answer)
  "ENTRY with ANSWER, an EVAL-RESULT or a DEBUGGER-STATE."
  (let ((entry (copy-lisp-entry entry)))
    (setf (lisp-entry-answer entry) answer
          (lisp-entry-view entry) nil
          (lisp-entry-exact entry) nil)
    (etypecase answer
      (repl:debugger-state
       (setf (lisp-entry-state entry) :stopped
             (lisp-entry-lines entry)
             (shorten (append (text-lines (repl:debugger-state-output answer))
                              (text-lines (repl:debugger-state-condition answer))))
             (lisp-entry-exact entry)
             (append (text-lines (repl:debugger-state-condition-type answer))
                     (loop for frame in (repl:debugger-state-frames answer)
                           repeat 5
                           append (text-lines (repl:frame-info-description frame)
                                              (format nil "~d: " (repl:frame-info-index frame)))))))
      (repl:eval-result
       (setf (lisp-entry-state entry) :done
             (lisp-entry-lines entry)
             (shorten (append (text-lines (repl:eval-result-output answer))
                              (if (repl:eval-result-aborted-p answer)
                                  '("Stopped.")
                                  (loop for value in (repl:eval-result-values answer)
                                        append (text-lines value "=> "))))))))
    entry))

(defun put-entry (model entry)
  "Put ENTRY in the place of the one with its id, or in front."
  (let ((entries (model-lisp-entries model)))
    (setf (model-lisp-entries model)
          (if (find (lisp-entry-id entry) entries :key #'lisp-entry-id)
              (substitute-if entry (lambda (other)
                                     (eql (lisp-entry-id entry) (lisp-entry-id other)))
                             entries)
              (cons entry (subseq entries 0 (min (1- *kept-entries*) (length entries)))))))
  model)

(defun entry-of (model id)
  (find id (model-lisp-entries model) :key #'lisp-entry-id))

(defun running-entry (model)
  (find :running (model-lisp-entries model) :key #'lisp-entry-state))

(defun stopped-entry (model)
  (find :stopped (model-lisp-entries model) :key #'lisp-entry-state))

;;; The images. Off the UI thread.

(defun own-image (console)
  "The image of the person of CONSOLE, started when there is none or when it ended."
  (bt2:with-lock-held ((console-lisp-lock console))
    ;; nothing starts after the console ended
    (unless (console-run console) (error "This console is closed."))
    (let* ((place (console-person-image console))
           (connection (and place (images:place-connection place))))
      (if (and connection (repl:repl-connected-p connection))
          place
          (progn
            (when place (images:stop-person-image place))
            (setf (console-person-image console) nil
                  (console-person-image console)
                  (images:start-person-image
                   (console-space console) (console-member console)
                   (format nil "repl/~a" (console-member console))
                   :resource (image-resource console))))))))

(defun end-own-image (console)
  (bt2:with-lock-held ((console-lisp-lock console))
    (let ((place (console-person-image console)))
      (when place
        (setf (console-person-image console) nil)
        (images:stop-person-image place)))))

(defun leave-the-instance (console)
  (let ((link (shiftf (console-instance-link console) nil)))
    (when link (images:detach-instance link))))

(defun close-lisp (console)
  "The image of the person ends with the console, and so does a REPL on the instance."
  (end-own-image console)
  (leave-the-instance console))

(defun place-of (console place)
  (ecase place
    (:own (own-image console))
    (:instance (or (console-instance-link console)
                   (error "This console is not attached to the instance any more.")))))

(defun lisp-task (console entry function)
  "Call FUNCTION off the UI thread; what it answers is the answer of ENTRY. A refusal of the
gate is said in words, and an image that ended is said too."
  (let ((space (console-space console)) (id (lisp-entry-id entry)))
    (ui:task (lambda ()
               (handler-case (list :answer (space:call-with-approvals space function))
                 (space:space-forbidden (condition)
                   (list :failed (refusal-text space condition) (princ-to-string condition)))
                 (images:image-did-not-start (condition)
                   (list :failed (format nil "Your Lisp did not start: ~a."
                                         (images:image-error-message condition))
                         (princ-to-string condition)))
                 (images:image-exists ()
                   (list :failed "Another console of yours has your Lisp." nil))
                 (repl:repl-connection-error (condition)
                   (list :failed "That Lisp ended. The next form starts a new one."
                         (princ-to-string condition)))))
             :message `(:lisp-answer ,id) :error-message `(:lisp-failed ,id))))

;;; Doing

(defun say-why-not (console model what)
  "NIL when WHAT is for the person now; else MODEL, which says why not."
  (multiple-value-bind (offered words exact) (lisp-offer console model what)
    (unless offered
      (setf (model-notice model) words
            (model-notice-exact model) exact)
      model)))

(defun to-the-prompt ()
  (ui:focus '("main" "work" "lisp" "form")))

(defun refresh-and-type (console model)
  "REFRESH, and the keyboard goes to the prompt when it is there."
  (multiple-value-bind (model command) (refresh console model)
    (values model (cond ((not (model-lisp-shown model)) command)
                        (command (ui:batch (to-the-prompt) command))
                        (t (to-the-prompt))))))

(defun toggle-lisp (console model)
  (cond ((model-lisp-shown model)
         (setf (model-lisp-shown model) nil)
         model)
        ((say-why-not console model :lisp))
        (t
         (setf (model-lisp-shown model) t
               (model-notice model) ""
               (model-notice-exact model) nil)
         (values model (to-the-prompt)))))

(defun hide-when-watched (console model)
  "Somebody else came: the pane goes, before they see more of it."
  (when (and (model-lisp-shown model) (watched-p console (console-run console) model))
    (setf (model-lisp-shown model) nil
          (model-notice model)
          "Somebody else can look at this window now, so your Lisp is hidden."
          (model-notice-exact model) nil))
  model)

(defun open-item (model)
  "The name of the item on the right side, or NIL."
  (destructuring-bind (&optional kind name) (model-detail model)
    (and (member kind '(:show :how :why)) name)))

(defun evaluate-typed (console model form)
  (let ((form (string-trim '(#\Space #\Newline #\Tab) form))
        (place (model-lisp-place model)))
    (cond ((string= "" form) model)
          ((say-why-not console model (if (eq :instance place) :instance :lisp)))
          ((running-entry model)
           (setf (model-notice model) "Your Lisp is busy. Wait for it, or press Interrupt.")
           model)
          (t
           (let* ((entry (make-lisp-entry :id (incf (model-lisp-count model))
                                          :place place :form form
                                          :lines (when (and (eq :own place)
                                                            (null (console-person-image console)))
                                                   '("Your Lisp starts. What it loads is compiled the first time, which can take a minute or two."))))
                  (left (stopped-entry model))
                  (name (open-item model)))
             (when left (put-entry model (left-alone left)))
             (setf (model-lisp-shown model) t
                   (model-lisp-typed model) ""
                   (model-notice model) "")
             (values (put-entry model entry)
                     (lisp-task console entry
                                (lambda ()
                                  (let ((place (place-of console place)))
                                    ;; a stop that is left behind is ended first
                                    (when left (abandon console left))
                                    (when (typep place 'images:person-image)
                                      (images:select-item place name))
                                    (images:evaluate place form))))))))))

(defun left-alone (entry)
  (let ((entry (copy-lisp-entry entry)))
    (setf (lisp-entry-state entry) :done
          (lisp-entry-lines entry) (append (lisp-entry-lines entry) '("Left there.")))
    entry))

(defun abandon (console entry)
  "Abort the stop of ENTRY. Its image may be gone."
  (let* ((state (lisp-entry-answer entry))
         (place (if (eq :own (lisp-entry-place entry))
                    (console-person-image console)
                    (console-instance-link console)))
         (restart (find-if #'abort-p (repl:debugger-state-restarts state))))
    (when (and place restart)
      (handler-case (images:pick-restart place state restart)
        (repl:repl-error () nil)))))

(defun pick-lisp-restart (console model id index)
  "Go on from the stop of the entry ID with its restart INDEX. One that takes a value gets what
is typed in the prompt."
  (let* ((entry (entry-of model id))
         (state (and entry (eq :stopped (lisp-entry-state entry)) (lisp-entry-answer entry)))
         (restart (and state (find index (repl:debugger-state-restarts state)
                                   :key #'repl:restart-info-index)))
         (takes (and restart (eq :some (repl:restart-info-arguments restart))))
         (value (string-trim " " (model-lisp-typed model))))
    (cond ((null restart) model)
          ((say-why-not console model (if (eq :instance (lisp-entry-place entry)) :instance :lisp)))
          ((and takes (string= "" value))
           (setf (model-notice model)
                 "Type the value in the prompt first, then press that again.")
           model)
          (t
           (let ((entry (copy-lisp-entry entry)))
             (setf (lisp-entry-state entry) :running)
             (when takes (setf (model-lisp-typed model) ""))
             (values (put-entry model entry)
                     (ui:batch (to-the-prompt)
                               (lisp-task console entry
                                          (lambda ()
                                            (images:pick-restart (place-of console (lisp-entry-place entry))
                                                                 state restart
                                                                 (and takes value)))))))))))

(defun look (console model id depth function)
  "Have the inspector of the person's image show what FUNCTION of its connection gives, DEPTH
steps into the value of the entry ID."
  (let ((entry (entry-of model id))
        (place (console-person-image console)))
    (if (and entry place (eq :own (lisp-entry-place entry)))
        (values model
                (ui:task (lambda ()
                           (funcall function (images:place-connection place)
                                    (lisp-entry-answer entry)))
                         :message `(:lisp-view ,id ,depth) :error-message `(:lisp-no-view ,id)))
        model)))

(defun put-view (model id depth view)
  (let ((entry (entry-of model id)))
    (when entry
      (let ((entry (copy-lisp-entry entry)))
        (setf (lisp-entry-view entry) view
              (lisp-entry-depth entry) depth)
        (put-entry model entry)))
    model))

(defun look-further (console model name id &optional index)
  (let* ((entry (entry-of model id))
         (depth (if entry (lisp-entry-depth entry) 0)))
    (ecase name
      (:lisp-look
       (look console model id 1
             (lambda (connection answer) (repl:repl-inspect-result connection answer))))
      (:lisp-part
       (look console model id (1+ depth)
             (lambda (connection answer)
               (declare (ignore answer))
               (repl:repl-inspect-part connection index))))
      (:lisp-back
       (if (< 1 depth)
           (look console model id (1- depth)
                 (lambda (connection answer)
                   (declare (ignore answer))
                   (repl:repl-inspector-pop connection)))
           (put-view model id 0 nil))))))

(defun start-lisp-again (console model)
  (or (say-why-not console model :lisp)
      (progn
        (setf (model-lisp-place model) :own
              (model-lisp-entries model) '()
              (model-notice model) "Your Lisp starts again.")
        (values model
                (ui:task (lambda ()
                           (leave-the-instance console)
                           (end-own-image console)
                           "A new one starts with the next form.")
                         :message '(:done) :error-message '(:failed "Your Lisp did not end"))))))

(defun use-the-instance (console model)
  (or (say-why-not console model :instance)
      (let ((space (console-space console)))
        (setf (model-notice model) "One moment: attaching to the instance.")
        (values model
                (ui:task (lambda ()
                           (handler-case
                               (progn
                                 (setf (console-instance-link console)
                                       (space:call-with-approvals
                                        space (lambda ()
                                                (images:attach-instance
                                                 space (console-member console)
                                                 :resource (instance-resource console)))))
                                 '(:attached))
                             (space:space-forbidden (condition)
                               (list :refused (refusal-text space condition)
                                     (princ-to-string condition)))))
                         :message '(:lisp-instance)
                         :error-message '(:failed "The instance could not be attached"))))))

(defun use-own-lisp (console model)
  (setf (model-lisp-place model) :own
        (model-notice model) "Back in your own Lisp.")
  (values model (ui:task (lambda () (leave-the-instance console) nil)
                         :message '(:lisp-left) :error-message '(:failed "It was not left"))))

(defun do-lisp (console model name arguments)
  "What the person does in the pane. MODEL is a copy already."
  (case name
    ;; the answers of tasks
    (:lisp-answer
     (destructuring-bind (id (kind answer &optional exact)) arguments
       (let ((entry (entry-of model id)))
         (when entry
           (put-entry model
                      (if (eq :answer kind)
                          (entry-answered entry answer)
                          (let ((entry (copy-lisp-entry entry)))
                            (setf (lisp-entry-state entry) :failed
                                  (lisp-entry-lines entry) (text-lines answer)
                                  (lisp-entry-exact entry) (text-lines exact))
                            entry))))
         ;; what the form did on the board, and its record
         (refresh console model))))
    (:lisp-failed
     (destructuring-bind (id condition) arguments
       (do-lisp console model :lisp-answer (list id (list :failed (princ-to-string condition))))))
    (:lisp-view
     (destructuring-bind (id depth view) arguments
       (put-view model id depth view)))
    (:lisp-no-view
     (setf (model-notice model) "There is nothing more to see there.")
     model)
    (:lisp-instance
     (destructuring-bind (answer) arguments
       (if (eq :attached (first answer))
           (setf (model-lisp-place model) :instance
                 (model-lisp-shown model) t
                 (model-notice model) "")
           (setf (model-notice model) (second answer)
                 (model-notice-exact model) (third answer)))
       (refresh-and-type console model)))
    (:lisp-left (refresh-and-type console model))
    (t
     (require-own-lisp console)
     (ecase name
       (lisp-console (toggle-lisp console model))
       (evaluate-form (evaluate-typed console model (getf arguments :form)))
       (restart-lisp (start-lisp-again console model))
       (use-instance (use-the-instance console model))
       (leave-instance (use-own-lisp console model))
       (:lisp-typed (setf (model-lisp-typed model) (or (first arguments) "")) model)
       (:lisp-paste
        (setf (model-lisp-typed model) (first arguments))
        (values model (to-the-prompt)))
       (:lisp-pick (pick-lisp-restart console model (first arguments) (second arguments)))
       (:lisp-interrupt
        (let ((place (if (eq :instance (model-lisp-place model))
                         (console-instance-link console)
                         (console-person-image console))))
          (values model
                  (ui:effect (lambda ()
                               (when place (images:interrupt place))
                               nil)))))
       ((:lisp-look :lisp-part :lisp-back)
        (apply #'look-further console model name arguments))))))

;;; Objects in what an image prints

(defparameter *object-kinds*
  '(("item" . :item) ("helper" . :helper) ("request" . :request) ("suggestion" . :lesson)
    ("draft" . :draft))
  "What DEMIURGE/CLIENT prints an object as, and the part of a line it is on the screen.")

(defun object-part (snapshot kind name)
  "The object of KIND called NAME as the person sees it, or NIL when they see none."
  (let ((number (ignore-errors (parse-integer name))))
    (flet ((with-id (plists) (find number plists :key (lambda (plist) (getf plist :id)))))
      (and (ecase kind
             (:item (find-entry snapshot name))
             (:helper (find name (snapshot-experts snapshot) :test #'equal
                                                             :key #'space:expert-entry-name))
             (:request (and number (with-id (snapshot-approvals snapshot))))
             (:lesson (and number (with-id (snapshot-lessons snapshot))))
             (:draft (and number (find number (snapshot-drafts snapshot) :key #'draft-row-id))))
           (list kind (if (member kind '(:request :lesson :draft)) number name))))))

(defun object-parts (snapshot text)
  "TEXT as the parts of a line: where it has #<item report> and the person sees such an item,
that item."
  (let ((parts '()) (from 0) (search-from 0))
    (loop
      (let* ((start (search "#<" text :start2 search-from))
             (end (and start (position #\> text :start start)))
             (space (and end (position #\Space text :start start :end end)))
             (kind (and space (cdr (assoc (subseq text (+ start 2) space) *object-kinds*
                                          :test #'equal))))
             (part (and kind (object-part snapshot kind (subseq text (1+ space) end)))))
        (cond ((null end)
               (when (< from (length text)) (push (subseq text from) parts))
               (return (nreverse parts)))
              (part
               (when (< from start) (push (subseq text from start) parts))
               (push part parts)
               (setf from (1+ end) search-from from))
              (t (setf search-from (+ start 2))))))))

;;; The pane

(defparameter *own-banner* "Your own Lisp, as ~a. Nothing typed here runs in the instance.")
(defparameter *instance-banner*
  "THE INSTANCE ITSELF. What you type runs in Demiurge, and is recorded as ~a's.")

(defun restart-button (entry restart)
  (ui:button (cond ((abort-p restart) "Stop")
                   ((eq :some (repl:restart-info-arguments restart))
                    (format nil "~a (the value in the prompt)"
                            (string-right-trim "." (repl:restart-info-description restart))))
                   (t (string-right-trim "." (repl:restart-info-description restart))))
             :key (format nil "restart-~d" (repl:restart-info-index restart))
             :on-click (list :lisp-pick (lisp-entry-id entry) (repl:restart-info-index restart))))

(defun own-restarts (state)
  "The restarts of what was evaluated, and the first that ends it: what comes after that one is
of the REPL."
  (loop for restart in (repl:debugger-state-restarts state)
        collect restart
        until (abort-p restart)))

(defun view-node (entry)
  "The inspector's view of a value of ENTRY."
  (let* ((view (lisp-entry-view entry))
         (rows '()) (row '()))
    (flet ((end-row () (when row (push (nreverse row) rows)) (setf row '())))
      (loop for part in (repl:inspector-view-parts view)
            for text = (or (repl:inspector-part-text part) "")
            do (if (eq :value (repl:inspector-part-kind part))
                   (push (ui:button (first (or (text-lines text) '(""))) :key (length row)
                                    :on-click (list :lisp-part (lisp-entry-id entry)
                                                    (repl:inspector-part-index part)))
                         row)
                   (loop for (line . more) on (uiop:split-string text :separator '(#\Newline))
                         do (when (string/= "" line)
                              (push (ui:text line :key (length row)) row))
                            (when more (end-row)))))
      (end-row))
    (ui:stack (append (list (ui:text (format nil "Inside ~a" (repl:inspector-view-title view))
                                     :key "title"))
                      (loop for nodes in (reverse rows)
                            for number from 0
                            repeat *entry-lines*
                            collect (ui:stack nodes :key number :direction :horizontal :gap :none))
                      (list (ui:button "Back" :key "back"
                                              :on-click (list :lisp-back (lisp-entry-id entry)))))
              :key "view" :gap :none)))

(defun lisp-entry-node (model snapshot entry)
  (let* ((id (lisp-entry-id entry)) (state (lisp-entry-state entry))
         (inside-p (and (eq :done state) (eq :own (lisp-entry-place entry))
                        (null (lisp-entry-view entry))
                        (typep (lisp-entry-answer entry) 'repl:eval-result)
                        (repl:eval-result-values (lisp-entry-answer entry)))))
    (ui:stack
     (append
      (list (ui:stack (remove nil
                              (list (ui:text (if (eq :instance (lisp-entry-place entry))
                                                 "instance> "
                                                 "> ")
                                             :key "place")
                                    (ui:button (cut-at-word (substitute #\Space #\Newline
                                                                        (lisp-entry-form entry))
                                                            90)
                                               :key "form" :tooltip "Put it in the prompt again"
                                               :on-click (list :lisp-paste (lisp-entry-form entry)))
                                    (and inside-p (ui:text " " :key "gap"))
                                    (and inside-p (ui:button "Look inside" :key "look"
                                                                           :on-click (list :lisp-look id)))))
                      :key "typed" :direction :horizontal :gap :none))
      (loop for line in (append (lisp-entry-lines entry)
                                (and (model-exact model) (lisp-entry-exact entry)))
            for number from 0
            collect (line-node model (%make-line 1 (object-parts snapshot line))
                               (format nil "line-~d" number) :width 110))
      (case state
        (:running (list (ui:text "  Working..." :key "working")
                        (ui:button "Interrupt" :key "interrupt" :on-click '(:lisp-interrupt))))
        (:stopped (list (ui:toolbar (mapcar (lambda (restart) (restart-button entry restart))
                                            (own-restarts (lisp-entry-answer entry)))
                                    :key "restarts" :label "How to go on"))))
      (and (lisp-entry-view entry) (list (view-node entry))))
     :key (format nil "entry-~d" id) :gap :none)))

(defun attached-sign (model)
  "What stays on the screen while the pane is hidden and the instance is attached, or NIL."
  (and (eq :instance (model-lisp-place model))
       (not (model-lisp-shown model))
       (ui:toolbar (list (ui:text "THE INSTANCE ITSELF is still attached to this console."
                                  :key "says")
                         (cmd:command-button 'leave-instance))
                   :key "attached" :label "Lisp in the instance")))

(defun lisp-pane (console model snapshot)
  (let* ((member (console-member console))
         (instance (eq :instance (model-lisp-place model)))
         (name (open-item model)))
    (ui:stack
     (list (ui:text (format nil (if instance *instance-banner* *own-banner*) member)
                    :key "banner")
           (ui:toolbar
            (remove nil
                    (list (and name (find-entry snapshot name)
                               (ui:button (format nil "Put ~a in the prompt" name) :key "paste"
                                          :on-click (list :lisp-paste
                                                          (format nil "~a(find-item ~s)"
                                                                  (model-lisp-typed model) name))))
                          (and (not instance) (cmd:command-button 'restart-lisp))
                          (if instance
                              (cmd:command-button 'leave-instance)
                              (cmd:command-button 'use-instance))))
            :key "lisp-commands" :label "Lisp")
           (ui:text-input "form" :key "form" :label (if instance "Instance" "Lisp")
                                 :value (model-lisp-typed model)
                                 :placeholder "a form, such as (items)"
                                 :on-change '(:lisp-typed) :on-submit '(evaluate-form :form))
           (ui:scroll (mapcar (lambda (entry) (lisp-entry-node model snapshot entry))
                              (model-lisp-entries model))
                      :key "entries" :a11y '(:label "What was typed")))
     :key "lisp" :gap :none :a11y '(:label "Lisp console"))))
