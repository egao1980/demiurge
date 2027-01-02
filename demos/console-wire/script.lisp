;;;; The script of the demo: one served space, and terminals that know it only through a
;;;; WebSocket on 127.0.0.1. The terminals are in memory: nobody's screen, mouse or keyboard
;;;; is used. run.lisp prints it, record.lisp films it.

(defpackage #:demiurge/console-wire/demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:apps #:demiurge/console/wire)
                    (#:wire #:ui-wire)
                    (#:ws #:ui-wire.ws)
                    (#:tui-wire #:ui-backend-tui/wire)
                    (#:terminal #:tui-backend-terminal))
  (:export #:play #:*cols* #:*rows*))

(in-package #:demiurge/console-wire/demo)

(defparameter *source* (merge-pathnames "incident/" (uiop:pathname-directory-pathname *load-truename*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *cols* 108)
(defparameter *rows* 24)

;;; The space --------------------------------------------------------------------------------

(defun copy-space-directory ()
  (let ((root (merge-pathnames (format nil "demiurge-console-wire-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun call-with-demo-space (function)
  (let ((root (copy-space-directory))
        (s nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (space:space-write s "owner" :report "The build takes two minutes.")
           (space:space-write s "owner" :timings '((:step "compile" :seconds 40)
                                                   (:step "tests" :seconds 75)))
           (space:space-write s "owner" :customer "Initech waits for the release.")
           (funcall function s))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun call-with-service (function s &rest options)
  "Call FUNCTION with the served apps of S."
  (let* ((wire (apply #'apps:make-app-wire options))
         (service (serve:serve-spaces s :port 0 :tokens '(("owner-token" . "owner")
                                                          ("claude-token" . "claude"))
                                        :wires (list wire))))
    (unwind-protect (funcall function wire)
      (serve:stop-serving-spaces service))))

;;; A terminal on another machine ------------------------------------------------------------

(defstruct seat name view tui)

(defun attach (name url &rest options)
  "NAME's terminal, attached to URL. OPTIONS are what its view says: a token or a code."
  (let ((view (apply #'wire:make-wire-view :class :text :reports t options)))
    (make-seat :name name :view view
               :tui (terminal:make-headless-tui
                     (tui-wire:make-ui-tui-view view (ws:wire-dial url))
                     :cols *cols* :rows *rows* :mouse t
                     :terminal-backend (make-instance 'terminal-backend-lisp:lisp-backend)))))

(defun leave (seat)
  (terminal:tui-stop (seat-tui seat) :timeout 5))

(defun shows (seat text)
  (or (terminal:tui-wait-for (seat-tui seat) text :timeout 20)
      (error "The terminal of ~a does not show ~s." (seat-name seat) text)))

(defun click (seat text)
  "The mouse on TEXT, once the terminal of SEAT shows it."
  (shows seat text)
  (loop for line in (terminal:tui-screen (seat-tui seat))
        for row from 0
        for col = (search text line)
        when col return (terminal:tui-click (seat-tui seat) (1+ col) row)))

(defun type-text (seat text)
  (terminal:tui-type (seat-tui seat) text))

(defun answer (url &rest options)
  "What a view is told that says OPTIONS at URL."
  (handler-case
      (let ((view (apply #'wire:make-wire-view options)))
        (wire:wire-view-connect view (ws:wire-dial url))
        (loop repeat 2000
              do (wire:wire-view-pump view)
                 (when (eq :connected (wire:wire-view-link view))
                   (wire:wire-view-close view)
                   (return "let in"))
                 (sleep 0.01)
              finally (return "no answer")))
    (wire:wire-refused (condition) (format nil "refused. ~a" (wire:wire-error-text condition)))))

(defun in-clear (s)
  "Serve S on an address that is not loopback (one of RFC 5737, nobody's) and decline."
  (block nil
    (handler-bind ((apps:apps-in-clear
                     (lambda (condition)
                       (return
                         (list (format nil "~(~a~): ~a" (type-of condition) condition)
                               (format nil "restart continue: ~a" (find-restart 'continue condition))
                               "Nobody took it, so nothing listens.")))))
      (serve:start-space-wire (apps:make-app-wire) (list s) :addresses '("192.0.2.1")))))

;;; The script -------------------------------------------------------------------------------

(defun play (stage)
  "Play the script. STAGE is called after each step with what it shows: a label, the seats
whose terminals to look at, and lines of text, either of them maybe none."
  (flet ((stage (label seats &rest lines) (funcall stage label seats lines)))
    (call-with-demo-space
     (lambda (s)
       (call-with-service
        (lambda (wire)
          (let* ((url (apps:app-url wire s "owner"))
                 (owner (attach "owner" url :token "owner-token"))
                 (ada nil) (code nil))
            (shows owner "Initech")
            (stage "The instance serves the console of a space. The owner's terminal attaches with a token"
                   (list owner))

            (multiple-value-bind (its-code dies ada-url) (apps:pair-member wire s "ada")
              (declare (ignore dies))
              (setf code its-code
                    ada (attach "ada" ada-url :pairing code :principal "owner"))
              (shows ada "The build takes")
              (stage "Ada has no token. The owner pairs her, and she types the code. Her view says it is the owner: nobody looks at that. She is ada, and she is not told that there is an item customer"
                     (list owner ada))

              (click ada " cause")
              (shows ada "[ Close ]")
              (click ada "[ Change... ]")
              (shows ada "What it should say")
              (type-text ada "The tests run one by one.")
              (shows ada "say: The tests run one by one.")
              (stage "Ada clicks an item and presses Change. The form is on her terminal only"
                     (list owner ada))

              (click ada "[ Save ]")
              (shows owner "The tests run")
              (shows ada "ada changed cause.")
              ;; the board is read again after the notice
              (shows ada "ada wrote it.")
              (stage "The gate lets ada conclude. The owner sees it, and whose it is" (list owner ada))

              (click ada " report")
              (shows ada "owner wrote it.")
              (click ada "[ All commands ]")
              (shows ada "Command:")
              (type-text ada "write-entry \"report\" \"All is well.\"")
              (shows ada "\"All is well.\"")
              (terminal:tui-press (seat-tui ada) :enter)
              (shows ada "ada may not change report.")
              (stage "Ada may not change the report, so its Change button is not there. She runs the command by its name all the same, and is told who may. The policy of the space decides, as for every other wire"
                     (list owner ada))

              (let ((second (attach "owner, a second terminal" url :token "owner-token")))
                (shows second "Initech")
                (click second " People ")
                (shows second "looks at")
                (shows owner "looks at")
                (stage "The owner's second terminal is on the same run: a click in one shows in both. Ada has another run"
                       (list owner second))
                (click second " Home ")
                (shows owner "Initech")
                (leave second))

              (flet ((told (who url &rest options)
                       (format nil "~48a ~a" who (apply #'answer url options))))
                (stage "Who is not let in" '()
                       (told "no token" url)
                       (told "no token, says it is the owner" url :principal "owner")
                       (told "a wrong token" url :token "owner-tokem")
                       (told "ada's credential at the owner's address" url
                             :token (wire:wire-view-token (seat-view ada)))
                       (told "the token of claude: agents are kept out"
                             (apps:app-url wire s "claude") :token "claude-token")
                       (told "somebody who is no member" (apps:app-url wire s "mallory")
                             :token "owner-token")
                       (told "the code again" ada-url :pairing code))))

            (apps:unpair-member wire s "ada")
            (loop repeat 1000
                  until (eq :detached (wire:wire-view-link (seat-view ada)))
                  do (sleep 0.01))
            (leave ada)
            (stage "The owner takes the pairing back. Ada's terminal ends by itself" '()
                   (format nil "ada's link: ~(~a~)" (wire:wire-view-link (seat-view ada))))
            (leave owner)))
        s)

       (call-with-service
        (lambda (wire)
          (let ((owner (attach "owner" (apps:app-url wire s "owner") :token "owner-token"))
                (claude (attach "claude" (apps:app-url wire s "claude") :token "claude-token")))
            (shows owner "Initech")
            (shows claude "The build takes")
            (click claude "[ All commands ]")
            (shows claude "Command:")
            (type-text claude "write-entry \"release\" \"0.22.0\"")
            (shows claude "\"0.22.0\"")
            (stage "Served again, with :agent-access :act. Now claude has a run too, and types a command line"
                   (list owner claude))

            (terminal:tui-press (seat-tui claude) :enter)
            (shows owner "Needs you (1)")
            (shows owner "claude asks your permission to change")
            (shows claude "One moment: claude changes release.")
            (stage "The policy asks. It is on top of the owner's Home; claude's command waits for a person, and claude is none"
                   (list owner claude))

            (click owner "[ Allow ]")
            (shows owner "Nothing needs you.")
            (shows owner "0.22.0")
            (shows claude "0.22.0")
            (stage "The owner allows it" (list owner claude))
            (leave claude)
            (leave owner)))
        s :agent-access :act)

       (apply #'stage "The tokens would be readable on a network, so that is asked first" '()
              (in-clear s))))))
