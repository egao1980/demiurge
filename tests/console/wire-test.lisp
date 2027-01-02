(in-package #:demiurge/console/tests)

;;; The apps of a served space over ui-wire: real sockets on 127.0.0.1. Who a view is for is
;;; never what the view says.

(defparameter *app-tokens*
  '(("owner-token" . "owner") ("ada-token" . "ada") ("claude-token" . "claude")
    ("user-token" . "user")))

(defun call-with-served-apps (function space &rest options
                              &key (tokens *app-tokens*) &allow-other-keys)
  "Call FUNCTION with the app wire that serves SPACE. OPTIONS but TOKENS are those of it."
  (let* ((wire (apply #'app-wire:make-app-wire
                      (loop for (key value) on options by #'cddr
                            unless (eq :tokens key) append (list key value))))
         (service (serve:serve-spaces space :port 0 :tokens tokens :wires (list wire))))
    (unwind-protect (funcall function wire)
      (serve:stop-serving-spaces service))))

(defmacro with-served-apps ((wire space &rest options) &body body)
  `(call-with-served-apps (lambda (,wire) ,@body) ,space ,@options))

(defun tree-text (view)
  (let ((*print-pretty* nil)) (prin1-to-string (ui-wire:wire-view-tree view))))

(defun await (view function)
  "Pump VIEW until FUNCTION is true; its value, or NIL after *PATIENCE*."
  (loop with end = (+ (get-internal-real-time)
                      (* *patience* internal-time-units-per-second))
        do (ui-wire:wire-view-pump view)
           (let ((value (funcall function)))
             (when value (return value)))
           (when (> (get-internal-real-time) end) (return nil))
           (sleep 0.01)))

(defun sees (view text)
  (await view (lambda () (and (search text (tree-text view)) t))))

(defun dial (url &rest options)
  "A wire view that said hello at URL; OPTIONS are those of make-wire-view."
  (let ((view (apply #'ui-wire:make-wire-view :reports t options)))
    (ui-wire:wire-view-connect view (ui-wire.ws:wire-dial url))
    view))

(defun refusal (url &rest options)
  "The reason and the text of the refusal of a view, or :CONNECTED when it is let in."
  (let ((view (apply #'dial url options)))
    (handler-case
        (prog1 (await view (lambda ()
                             (and (eq :connected (ui-wire:wire-view-link view)) :connected)))
          (ui-wire:wire-view-close view))
      (ui-wire:wire-refused (condition)
        (list (ui-wire:wire-error-reason condition) (ui-wire:wire-error-text condition))))))

(defun labelled (view label)
  "The key path of the node of VIEW with the label LABEL."
  (labels ((walk (nodes path)
             (loop for (nil key props children) in nodes
                   for here = (append path (list key))
                   thereis (if (equal label (cdr (assoc :label props)))
                               here
                               (walk children here)))))
    (walk (ui-wire:wire-view-tree view) '())))

(defun fire (view path event &rest payload)
  "What the person or agent at VIEW does, and the result the run tells."
  (let ((id (getf (apply #'ui-wire:wire-view-fire view path event payload) :id)))
    (await view (lambda ()
                  (find id (ui-wire:wire-view-results view)
                        :key (lambda (result) (getf result :id)))))))

(defun wire-row (view name)
  "Where the table of entries that VIEW shows has the row NAME."
  (labels ((rows (nodes)
             (loop for (nil key props children) in nodes
                   thereis (if (equal key "entries")
                               (cdr (assoc :rows props))
                               (rows children)))))
    (position name (rows (ui-wire:wire-view-tree view)) :key #'second :test #'equal)))

(defun opened-entry-p (view entry)
  "Is ENTRY the one on the right of what VIEW shows?"
  (labels ((title (nodes)
             (loop for (nil key props children) in nodes
                   thereis (if (equal key "title")
                               (rassoc entry props :test #'equal)
                               (title children)))))
    (and (title (ui-wire:wire-view-tree view)) t)))

(defun open-over-the-wire (view entry)
  (fire view '("main" "body" "tabs" "home" "entries") :activate (wire-row view entry))
  (ok (await view (lambda () (opened-entry-p view entry)))))

(defun write-over-the-wire (view entry value)
  (open-over-the-wire view entry)
  (ok (sees view "write-entry"))
  (fire view '("main" "body" "detail" "actions" "change" "write-entry") :click)
  (ok (sees view "item-form"))
  (fire view '("main" "item-form" "form") :submit (list :value value)))

(defun command-line (view line)
  "VIEW types LINE into the palette: how an agent runs a command that has arguments, for no
form opens for one."
  (fire view '("main" "commands" "palette") :click)
  (ok (sees view "command-palette"))
  (fire view '("main" "command-palette" "line") :submit line))

(defun consoles-on-board (space)
  (count-if (lambda (id) (typep id 'console:console))
            (bb:list-section-write-interceptors (space:space-board space))))

;;; The member --------------------------------------------------------------------------------

(deftest a-member-works-over-the-wire
  (with-space (s)
    (fill-board s)
    (with-served-apps (wire s)
      (let ((view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
        (ok (sees view "You are owner."))
        (ok (sees view "The tests run one by one."))
        (testing "what others write comes by itself"
          (space:space-write s "claude" :cause "The linker.")
          (ok (sees view "The linker.")))
        (testing "and the member writes"
          (write-over-the-wire view "report" "Three minutes now.")
          (ok (sees view "Three minutes now."))
          (ok (equal "owner" (space:section-author s :report))))
        (testing "a second view of the member is on the same run"
          (let ((second (dial (app-wire:app-url wire s "owner") :token "owner-token")))
            (ok (sees second "Three minutes now."))
            (ok (equal (ui-wire:wire-view-run-id view) (ui-wire:wire-view-run-id second)))))
        (fire view '("main" "body" "tabs") :select "members")
        (testing "nobody is there who did not come"
          (ok (sees view "\"owner\" \"looks at this console\""))
          (ng (search "\"user\" \"looks at this console\"" (tree-text view))))))))

(deftest the-wire-decides-the-member
  (with-space (s)
    (fill-board s)
    (space:space-write s "owner" :salaries '(("ada" 4711)))
    (with-served-apps (wire s)
      (dolist (claim '("owner" "user" (:person "user") (:person "owner") (:agent "claude")))
        (testing (format nil "ada says she is ~s" claim)
          (let ((view (dial (app-wire:app-url wire s "ada")
                            :token "ada-token" :principal claim))
                (cause (format nil "Claimed ~s." claim)))
            (ok (sees view "You are ada."))
            (ok (sees view "The build takes"))
            (write-over-the-wire view "cause" cause)
            (ok (await view (lambda () (equal cause (space:space-read s "owner" :cause)))))
            (ok (equal "ada" (space:section-author s :cause)))
            (testing "and is told nothing she may not read"
              (let ((all (prin1-to-string (ui-wire:wire-view-frames view))))
                (ng (search "salaries" all))
                (ng (search "4711" all))))
            (ui-wire:wire-view-close view)))))))

(deftest what-the-gate-refuses-over-the-wire
  (with-space (s)
    (fill-board s)
    (with-served-apps (wire s)
      (let ((view (dial (app-wire:app-url wire s "ada") :token "ada-token")))
        (ok (sees view "The build takes"))
        (testing "what she may not change has no button for it"
          (open-over-the-wire view "report")
          (ok (sees view "why-entry"))
          (ng (search "write-entry" (tree-text view))))
        (testing "and by its name the gate refuses, and says who may"
          (command-line view "write-entry \"report\" \"All is well.\"")
          (ok (sees view "ada may not change report. owner and user may.")))
        (ok (equal "The build takes two minutes." (space:space-read s "owner" :report)))))))

;;; Refusals ------------------------------------------------------------------------------------

(deftest no-token-no-access
  (with-space (s)
    (fill-board s)
    (with-served-apps (wire s)
      (let* ((owner (app-wire:app-url wire s "owner"))
             (base (subseq owner 0 (search (space:space-name s) owner)))
             (answer (refusal owner)))
        (ok (eq :token (first answer)))
        (flet ((same (what url &rest options)
                 (testing what (ok (equal answer (apply #'refusal url options))))))
          (same "a wrong one" owner :token "owner-tokem")
          (same "an empty one" owner :token "")
          (same "a name for a token" owner :token "owner" :principal "owner")
          (same "the one of another member" owner :token "ada-token" :principal "owner")
          (testing "who is not let in cannot find out who or what there is"
            (same "an agent" (app-wire:app-url wire s "claude") :token "claude-token")
            (same "no member" (app-wire:app-url wire s "nobody") :token "owner-token")
            (same "an expert" (app-wire:app-url wire s "slowest-step") :token "owner-token")
            (same "no space" (format nil "~anone/console/owner" base) :token "owner-token")
            (same "no app" (format nil "~a~a/editor/owner" base (space:space-name s))
                  :token "owner-token"))
          (testing "the name of the display's own person is for nobody"
            (same "its token" (app-wire:app-url wire s "user") :token "user-token")))
        (testing "a code that was never issued is refused everywhere alike"
          (ok (eq :pairing (first (refusal owner :pairing "K7QX-2M9D"))))
          (ok (equal (refusal owner :pairing "K7QX-2M9D")
                     (refusal (app-wire:app-url wire s "nobody") :pairing "K7QX-2M9D"))))))))

(deftest a-hello-that-no-view-writes
  (with-space (s)
    (with-served-apps (wire s)
      (flet ((answer (hello)
               (let ((channel (ui-wire.ws:wire-dial (app-wire:app-url wire s "owner"))))
                 (unwind-protect
                      (progn (ui-wire:channel-send channel hello)
                        (ui-wire:channel-receive channel :timeout *patience*))
                   (ui-wire:channel-close channel)))))
        (testing "a token that is half a character"
          (ok (search "\"reason\":\"token\""
                      (answer "{\"type\":\"hello\",\"versions\":[1],\"token\":\"\\ud800\"}"))))
        (testing "a token that is no string"
          (ok (search "\"reason\":\"malformed\""
                      (answer "{\"type\":\"hello\",\"versions\":[1],\"token\":[\"owner-token\"]}"))))
        (testing "no hello at all"
          (ok (search "\"type\":\"refused\"" (answer "{\"type\":\"events\",\"events\":[]}")))))
      (testing "the run is there for who has the token"
        (ok (eq :connected (refusal (app-wire:app-url wire s "owner") :token "owner-token")))))))

(deftest what-a-browser-may-not-dial
  (with-space (s)
    (with-served-apps (wire s)
      (flet ((status (url &rest headers)
               (handler-case (ui-wire.ws:wire-dial url :headers headers)
                 (ui-wire.ws:wire-dial-error (condition)
                   (ui-wire.ws:wire-dial-error-status condition)))))
        (let ((url (app-wire:app-url wire s "owner")))
          (ok (eql 403 (status url '("Origin" . "https://elsewhere.example"))))
          (testing "a page whose name was bound to this machine"
            (ok (eql 403 (status url '("Host" . "elsewhere.example")))))
          (ok (eql 404 (status (format nil "ws://127.0.0.1:~d/ws"
                                       (app-wire:app-wire-port wire))))))))))

(deftest without-tokens-nobody-comes-in
  (testing "MCP on loopback has the member local then; an app has nobody"
    (with-space (s)
      (with-served-apps (wire s :tokens '())
        (let ((url (app-wire:app-url wire s "owner")))
          (ok (eq :token (first (refusal url))))
          (ok (eq :token (first (refusal url :token "" :principal "owner")))))
        (testing "but who is paired"
          (multiple-value-bind (code dies url) (app-wire:pair-member wire s "owner")
            (declare (ignore dies))
            (ok (sees (dial url :pairing code) "You are owner."))))))))

(deftest tokens-do-not-go-in-clear
  (testing "off loopback: nothing is bound before somebody says so"
    (with-space (s)
      (let ((wire (app-wire:make-app-wire)))
        (dolist (address '("192.0.2.1" "0.0.0.0"))
          (ok (signals (serve:start-space-wire wire (list s) :tokens *app-tokens*
                                                             :addresses (list "127.0.0.1" address))
                       'app-wire:apps-in-clear)))
        (ok (null (app-wire:app-wire-port wire)))))))

;;; Pairing -------------------------------------------------------------------------------------

(deftest a-paired-view
  (with-space (s)
    (fill-board s)
    (with-served-apps (wire s)
      (multiple-value-bind (code dies url) (app-wire:pair-member wire s "ada")
        (ok (realp dies))
        (let ((view (dial url :pairing (string-downcase code) :principal "owner")))
          (ok (sees view "You are ada."))
          (testing "the code works once"
            (ok (eq :pairing (first (refusal url :pairing code)))))
          (testing "the credential is for this member's address only"
            (let ((credential (ui-wire:wire-view-token view)))
              (ok (stringp credential))
              (ok (eq :connected (refusal url :token credential)))
              (ok (eq :token (first (refusal (app-wire:app-url wire s "owner")
                                             :token credential))))))
          (testing "until it is taken back"
            (ok (= 1 (app-wire:unpair-member wire s "ada")))
            (ok (await view (lambda () (eq :detached (ui-wire:wire-view-link view)))))
            (ok (eq :token (first (refusal url :token (ui-wire:wire-view-token view)))))
            (ok (= 0 (app-wire:unpair-member wire s "ada"))))
          (testing "who has the token of the service stays"
            (ok (eq :connected (refusal url :token "ada-token")))))))))

(deftest who-is-not-paired
  (with-space (s)
    (with-served-apps (wire s)
      (dolist (name '("claude" "user" "nobody" "slowest-step"))
        (testing name
          (ok (signals (app-wire:pair-member wire s name) 'serve:serve-error))))
      (ok (signals (app-wire:pair-member wire s "owner" :app "editor") 'space:unknown-app)))
    (testing "nor anybody by a wire that does not serve"
      (ok (signals (app-wire:pair-member (app-wire:make-app-wire) s "owner")
                   'serve:serve-error)))))

;;; A terminal -------------------------------------------------------------------------------

(defun terminal (url &rest options)
  "A terminal in memory that shows what is at URL, as a second one on another machine does."
  (terminal:make-headless-tui
   (tui-wire:make-ui-tui-view
    (apply #'ui-wire:make-wire-view :class :text :reports t options)
    (ui-wire.ws:wire-dial url))
   :cols 140 :rows 26 :mouse t
   :terminal-backend (make-instance 'terminal-backend-lisp:lisp-backend)))

(defun click-on (tui text)
  "The mouse on TEXT, once the terminal shows it."
  (terminal:tui-wait-for tui text)
  (loop for line in (terminal:tui-screen tui)
        for row from 0
        for col = (search text line)
        when col return (terminal:tui-click tui (1+ col) row)))

(deftest two-terminals
  (with-space (s)
    (fill-board s)
    (with-served-apps (wire s)
      (multiple-value-bind (code dies url) (app-wire:pair-member wire s "ada")
        (declare (ignore dies))
        (let ((owner (terminal (app-wire:app-url wire s "owner") :token "owner-token"))
              (ada (terminal url :pairing code)))
          (unwind-protect
               (progn
                 (ok (terminal:tui-wait-for owner "You are owner."))
                 (ok (terminal:tui-wait-for ada "You are ada."))
                 (testing "what one writes with the mouse and the keys, the other sees"
                   (click-on ada "cause")
                   (terminal:tui-wait-for ada "Close")
                   (click-on ada "Change...")
                   (terminal:tui-wait-for ada "What it should say")
                   (terminal:tui-type ada "The linker.")
                   (terminal:tui-wait-for ada "The linker.")
                   (click-on ada "[ Save ]")
                   (ok (terminal:tui-wait-for owner "ada wrote"))
                   (ok (equal "ada" (space:section-author s :cause))))
                 (testing "each has a board of its own"
                   (ok (find-if (lambda (line) (search "salaries" line))
                                (terminal:tui-screen owner)))
                   (ng (find-if (lambda (line) (search "salaries" line))
                                (terminal:tui-screen ada)))))
            (terminal:tui-stop owner :timeout 5)
            (terminal:tui-stop ada :timeout 5)))))))

;;; Agents ---------------------------------------------------------------------------------------

(deftest an-agent-over-the-wire
  (with-space (s)
    (fill-board s)
    (space:space-write s "owner" :salaries '(("ada" 4711)))
    (with-served-apps (wire s :agent-access :act)
      (let ((agent (dial (app-wire:app-url wire s "claude") :token "claude-token"
                                                            :principal "owner"))
            (owner (dial (app-wire:app-url wire s "owner") :token "owner-token")))
        (ok (sees agent "You are claude."))
        (ok (sees agent "The build takes"))
        (ok (sees owner "4711"))
        (testing "is its member, and sees what this one may read"
          (command-line agent "write-entry \"release\" \"0.16.0\"")
          (ok (sees agent "One moment: claude changes release."))
          (ng (search "4711" (prin1-to-string (ui-wire:wire-view-frames agent)))))
        (ok (sees owner "claude asks your permission to change release: 0.16.0"))
        (testing "does not answer for a person"
          (command-line agent "approve-request 1")
          (ok (sees agent "The command is not available now"))
          (ng (space:space-read s "owner" :release)))
        (testing "a person does"
          (fire owner (labelled owner "Allow") :click)
          (ok (sees agent "claude changed release."))
          (ok (equal "0.16.0" (space:space-read s "owner" :release)))
          (ok (equal "claude" (space:section-author s :release))))))))

(deftest an-agent-that-may-only-look
  (with-space (s)
    (fill-board s)
    (with-served-apps (wire s :agent-access :read)
      (let ((agent (dial (app-wire:app-url wire s "claude") :token "claude-token")))
        (ok (sees agent "The build takes"))
        (let ((result (fire agent '("main" "commands" "exact") :click)))
          (ok (eq :refused (getf result :status)))
          (ok (eq :denied (getf result :reason)))))
      (testing "a person acts all the same"
        (let ((owner (dial (app-wire:app-url wire s "owner") :token "owner-token")))
          (ok (sees owner "The build takes"))
          (ok (eq :applied (getf (fire owner '("main" "commands" "exact") :click)
                                 :status))))))))

(deftest two-wires-on-one-space
  (testing "one for persons, one that lets agents look"
    (with-space (s)
      (let* ((persons (app-wire:make-app-wire))
             (agents (app-wire:make-app-wire :agent-access :read))
             (service (serve:serve-spaces s :port 0 :tokens *app-tokens*
                                            :wires (list persons agents))))
        (unwind-protect
             (flet ((claude (wire)
                      (refusal (app-wire:app-url wire s "claude") :token "claude-token")))
               (ok (eq :token (first (claude persons))))
               (ok (eq :connected (claude agents)))
               (ok (signals (serve:start-space-wire agents (list s)) 'serve:serve-error)))
          (serve:stop-serving-spaces service))))))

;;; A run --------------------------------------------------------------------------------------

(deftest a-person-closes-the-window
  (with-space (s)
    (with-served-apps (wire s)
      (let* ((url (app-wire:app-url wire s "owner"))
             (view (dial url :token "owner-token"))
             (ada (dial (app-wire:app-url wire s "ada") :token "ada-token")))
        (ok (sees view "You are owner."))
        (ok (sees ada "You are ada."))
        (ui-wire:wire-view-fire view '("main") :close)
        (ok (await view (lambda () (not (eq :connected (ui-wire:wire-view-link view))))))
        (testing "the next view has a new run"
          (let ((next (dial url :token "owner-token")))
            (ok (sees next "You are owner."))
            (ng (equal (ui-wire:wire-view-run-id view) (ui-wire:wire-view-run-id next)))))
        (testing "another member saw nothing of it"
          (space:space-write s "owner" :report "Still here.")
          (ok (sees ada "Still here.")))
        (testing "one console for each run follows the board"
          (ok (= 2 (consoles-on-board s))))))))

(defclass brittle-console (console:console) ())

(defmethod ui:ui-update :before ((console brittle-console) model message)
  (when (equal message '(:tab "control")) (error "Not today.")))

(deftest an-error-of-the-program
  (testing "costs the message, not the run or the process"
    (let ((program (space:find-app-program "demiurge/console")))
      (space:register-app-program "demiurge/console"
                                  (lambda (space member)
                                    (make-instance 'brittle-console :space space :member member)))
      (unwind-protect
           (with-space (s)
             (with-served-apps (wire s)
               (let ((view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
                 (ok (sees view "You are owner."))
                 (fire view '("main" "body" "tabs") :select "control")
                 (fire view '("main" "body" "tabs") :select "members")
                 (ok (sees view "looks at this console")))))
        (space:register-app-program "demiurge/console" program)))))

(deftest a-served-run-keeps-no-log
  (with-space (s)
    (with-served-apps (wire s)
      (let ((view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
        (space:space-write s "owner" :report "Something new.")
        (ok (sees view "Something new."))
        (let ((runs (remove-if-not (lambda (run)
                                     (let ((program (ui:ui-run-program run)))
                                       (and (typep program 'console:console)
                                            (eq s (console:console-space program)))))
                                   (loop for run in (ui:ui-runs) collect (ui:find-ui-run (getf run :name))))))
          (testing "one for each who has a token and is let in"
            (ok (= 2 (length runs))))
          (ok (every (lambda (run) (null (headless:ui-ops run))) runs)))))))

(deftest when-the-service-ends
  (with-space (s)
    (let ((view nil) (url nil))
      (with-served-apps (wire s)
        (setf url (app-wire:app-url wire s "owner")
              view (dial url :token "owner-token"))
        (ok (sees view "You are owner.")))
      (ok (await view (lambda () (not (eq :connected (ui-wire:wire-view-link view))))))
      (ok (signals (ui-wire.ws:wire-dial url) 'ui-wire.ws:wire-dial-error))
      (testing "the space is open, and nothing is left on its board"
        (ok (space:space-open-p s))
        (ok (= 0 (consoles-on-board s)))))))

(deftest a-closed-space-lets-nobody-in
  (with-space (s)
    (with-served-apps (wire s)
      (let ((url (app-wire:app-url wire s "owner")))
        (ok (eq :connected (refusal url :token "owner-token")))
        (space:close-space s)
        (ok (eq :token (first (refusal url :token "owner-token"))))))))

;;; The [[app]] entry --------------------------------------------------------------------------

(deftest the-manifest-names-the-program
  (with-space (s)
    (testing "run-app opens it here"
      (let* ((seen nil)
             (thread (bt2:make-thread
                      (lambda ()
                        (console:run-app s "console" "ada"
                                         :backend (make-instance 'headless:headless-backend)
                                         :name "app-test")))))
        (loop repeat 500 until (setf seen (ui:find-ui-run "app-test")) do (sleep 0.01))
        (ok (eq :none (ui:ui-run-agent-access seen)))
        (ui:ui-stop seen)
        (bt2:join-thread thread)
        (ok (= 0 (consoles-on-board s)))))
    (testing "an app that is not there"
      (ok (signals (console:run-app s "editor" "owner") 'space:unknown-app)))
    (testing "somebody who is no member"
      (ok (signals (console:run-app s "console" "nobody") 'console:not-a-member)))))

(deftest a-program-nobody-registered
  (let* ((name "demiurge/console")
         (at (search name *manifest*))
         (*manifest* (concatenate 'string (subseq *manifest* 0 at) "demiurge/nothing"
                                  (subseq *manifest* (+ at (length name))))))
    (with-space (s)
      (ok (signals (space:make-app s "console" "owner") 'space:unknown-app-program))
      (let ((wire (app-wire:make-app-wire)))
        (ok (signals (serve:serve-spaces s :port 0 :tokens *app-tokens* :wires (list wire))
                     'space:unknown-app-program))
        (testing "is told to who serves, and nothing runs"
          (ng (app-wire:app-wire-port wire)))))))
