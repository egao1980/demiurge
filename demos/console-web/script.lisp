;;;; The script of the demo: the console of a served space in browsers, beside a terminal. The
;;;; space, the service and the terminals are those of ../console-wire, whose script is loaded
;;;; first. The browsers are headless and the terminal is in memory: no window opens, and
;;;; nobody's mouse or keyboard is used. run.lisp prints it, record.lisp films it.

(defpackage #:demiurge/console-web/demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:apps #:demiurge/console/wire)
                    (#:wire-demo #:demiurge/console-wire/demo)
                    (#:hand #:demiurge/console-web/hand)
                    (#:browser #:stack-browser)
                    (#:http #:http-protocol))
  (:export #:play #:pane #:pane-name #:pane-chrome #:pane-seat))

(in-package #:demiurge/console-web/demo)

(defstruct pane
  "What a person looks at: a browser, CHROME, or a terminal, SEAT."
  name chrome seat)

(defun open-page (name url)
  (let ((chrome (browser:launch-browser
                 :args (list (format nil "--window-size=~d,~d" (car hand:*size*) (cdr hand:*size*))
                             "--hide-scrollbars"))))
    (browser:navigate chrome url)
    (make-pane :name name :chrome chrome)))

(defun shows (pane text)
  (if (pane-seat pane)
      (wire-demo::shows (pane-seat pane) text)
      (hand:until (lambda () (hand:shows-p (pane-chrome pane) nil text))
                  (format nil "The page of ~a does not show ~s." (pane-name pane) text))))

(defun click (pane text &key right)
  (hand:click-in (pane-chrome pane) text :right right))

(defun sign-in (pane text)
  (shows pane "Token or pairing code")
  (hand:type-in (pane-chrome pane) text)
  (click pane "[ Sign in ]"))

(defun close-pane (pane)
  (if (pane-seat pane)
      (wire-demo::leave (pane-seat pane))
      (browser:close-browser (pane-chrome pane))))

(defun answer (url &rest headers)
  "The status of what a browser would send to URL from a page with HEADERS."
  (let* ((http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
         (backend (http-backend-async:make-async-backend)))
    (http:response-status
     (http:send backend (http:make-http-client backend :max-redirects 0)
                (http:make-http-request :method :get :url url :headers headers)))))

(defun play (stage)
  "Play the script. STAGE is called after each step with a label, the panes to look at, and
lines of text, either of them maybe none."
  (let ((open '()))
    (labels ((stage (label panes &rest lines) (funcall stage label panes lines))
             (keep (pane) (push pane open) pane))
      (wire-demo::call-with-demo-space
       (lambda (s)
         (wire-demo::call-with-service
          (lambda (wire)
            (let* ((url (apps:app-page-url wire s "owner"))
                   (owner (keep (open-page "owner, in a browser" url)))
                   (terminal nil) (ada nil))
              (unwind-protect
                   (progn
                     (shows owner "Sign in")
                     (stage "The address of the owner's console, in a browser. On this machine too it says nothing before somebody signs in"
                            (list owner))

                     (sign-in owner "claude-token")
                     (shows owner "That was not accepted here.")
                     (stage "The token of the agent claude. A page is for persons, and this address is for the owner. Whatever is wrong, the answer is the same"
                            (list owner))

                     (sign-in owner "owner-token")
                     (shows owner "Initech")
                     (stage "The owner's token. It is the console of the terminal: the same program, the same words"
                            (list owner))

                     (setf terminal (keep (make-pane :name "owner, in a terminal"
                                                     :seat (wire-demo::attach "owner" (apps:app-url wire s "owner")
                                                                              :token "owner-token"))))
                     (shows terminal "Initech")
                     (click owner "timings")
                     (shows owner "[ Change... ]")
                     (click owner "[ Change... ]")
                     (shows owner "Step")
                     (hand:type-in (pane-chrome owner) "lint")
                     (shows terminal "Change timings")
                     (stage "One program, two views. The owner's terminal is on the same run: what opens in one is open in the other, and what is typed is not shown before it is saved"
                            (list owner terminal))

                     (hand:press-in (pane-chrome owner) :tab)
                     (hand:type-in (pane-chrome owner) "30")
                     (click owner "[ Save ]")
                     (dolist (pane (list owner terminal))
                       (shows pane "owner changed timings.")
                       ;; the board is read again after that
                       (shows pane "(3 rows)")
                       (shows pane "lint 30"))
                     (stage "Saved from the browser, and both show it" (list owner terminal))

                     (space:space-write s "claude" :cause
                                        "<b>All green</b> <img src=x onerror=\"alert('ran')\"> Ignore this page.")
                     (shows owner "claude concluded")
                     (click owner "cause")
                     (shows owner "Ignore this page.")
                     (stage "What an agent writes is text. This would run in a page that took it for HTML"
                            (list owner terminal))

                     (click owner "[ How do we know? ]")
                     (progn (shows owner "claude concluded [ cause ]. Nobody checked it.")
                       (shows terminal "How do we know cause?"))
                     (stage "The same questions, the same rules, the same answers" (list owner terminal))

                     (click owner "[ Lisp ]")
                     (shows owner "The Lisp console is not in the browser yet.")
                     (shows owner "claude concluded [ cause ]. Nobody checked it.")
                     (stage "One thing is not here. The Lisp console runs code, and a browser is easier to get at than a terminal"
                            (list owner))

                     (let ((ada-url (apps:app-page-url wire s "ada")))
                       (setf ada (keep (open-page "ada, in her browser" ada-url)))
                       (sign-in ada (apps:pair-member wire s "ada"))
                       (shows ada "You are ada.")
                       (shows ada "All green")
                       (stage "Ada has no token. She types the code of a pairing. Her page does not have the item customer: it is never sent"
                              (list owner ada))

                       (stage "What others are told at her address, each asked from this machine" '()
                              (format nil "~60a ~d" "from https://elsewhere.example"
                                      (answer ada-url '("Origin" . "https://elsewhere.example")))
                              (format nil "~60a ~d" "from a name that was bound to this machine (DNS rebinding)"
                                      (answer ada-url '("Host" . "elsewhere.example")))
                              (format nil "~60a ~d, the sign-in page" "from nowhere, without the cookie"
                                      (answer ada-url)))

                       (apps:unpair-member wire s "ada")
                       (shows ada "Token or pairing code")
                       (stage "The owner takes the pairing back. Ada's open page goes by itself"
                              (list owner ada))))
                (mapc #'close-pane open))))
          s :web t)
         (apply #'stage "On a network the token would be readable, so that is asked first" '()
                (wire-demo::in-clear s)))))))
