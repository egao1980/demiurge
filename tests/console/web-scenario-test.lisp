(in-package #:demiurge/console/tests)

;;; The scripts of demos/console, demos/console-drafts and demos/assistant, played twice: by a
;;; person at a terminal and by one at a browser (demos/console-web/hand.lisp). Both end with
;;; the same space. The browser is headless: no window opens, and it takes nobody's keyboard.
;;;
;;; They need Chrome, Chromium or Edge, and are skipped without one. Where there has to be one,
;;; as in CI, DEMIURGE_BROWSER_TESTS=1 makes that an error.

(defun browser-p ()
  (or (stack-browser:installed-browsers)
      ;; The runners of GitHub have one: a skip there would hide that nothing was tested. The
      ;; image that CI uses on Linux has none, and the job `web` is for that.
      (and (or (uiop:getenvp "DEMIURGE_BROWSER_TESTS")
               (and (uiop:getenvp "CI") (not (uiop:getenvp "CL_CI_IMAGE"))))
           (error "There is no browser, and there has to be one here."))))

(defun demo-file (name)
  (asdf:system-relative-pathname "demiurge" (format nil "demos/~a" name)))

(defun load-demo (&rest names)
  ;; the scripts define the same again when two tests load them
  (handler-bind ((warning #'muffle-warning))
    (dolist (name names) (load (demo-file name)))))

(defun demo-call (package name &rest arguments)
  "Call a function of a script: its package is there once the script is loaded."
  (apply (uiop:find-symbol* name package) arguments))

(defun timeless (value)
  "VALUE without the times in its records."
  (cond ((and (consp value) (keywordp (first value)) (ignore-errors (evenp (length value))))
         (loop for (key part) on value by #'cddr
               for name = (string key)
               unless (or (member key '(:at :deadline :opened :decided)) (uiop:string-suffix-p name "-AT"))
                 append (list key (timeless part))))
        ((consp value) (cons (timeless (car value)) (timeless (cdr value))))
        (t value)))

(defun what-is-there (space)
  "Every section of SPACE that its owner may read: the name, the value and the author."
  (loop for name in (sort (mapcar (lambda (key) (string-downcase (string key)))
                                  (bb:list-sections (space:space-board space)))
                          #'string<)
        when (space:section-readable-p space "owner" name)
          collect (list name (timeless (space:space-read space "owner" name))
                        (space:section-author space name))))

(defun space-of (run) (console:console-space (ui:ui-run-program run)))

(defun not-on-the-page (run page)
  "The texts, headings and buttons of the program of RUN that PAGE, a text, has not."
  (let ((outline (outline run)) (*read-eval* nil))
    (loop for role in '("text \"" "heading \"" "button \"")
          nconc (loop for start = (search role outline) then (search role outline :start2 end)
                      while start
                      for (text end) = (multiple-value-list
                                        (read-from-string outline t nil
                                                          :start (+ start (1- (length role)))))
                      unless (search (demo-call '#:demiurge/console-web/hand '#:bare text) page)
                        collect text))))

(defun play-in-terminal (play)
  "The labels of the script that PLAY plays, and what is in the space at the last one."
  (let ((labels '()) (last nil))
    (funcall play (lambda (run label)
                    (push label labels)
                    (setf last (what-is-there (space-of run)))))
    (values (nreverse labels) last)))

(defun play-in-browser (play package)
  "As PLAY-IN-TERMINAL, and what the page did not show, by label."
  (let ((missing '()) (labels '()) (last nil))
    (demo-call '#:demiurge/console-web/hand '#:call-with-browser-hand package
               (lambda ()
                 (funcall play
                          (lambda (run label)
                            (push label labels)
                            (unless (soon (lambda ()
                                            (null (not-on-the-page run (page-now)))))
                              (push (cons label (not-on-the-page run (page-now))) missing))
                            (setf last (what-is-there (space-of run)))))))
    (values (nreverse labels) last missing)))

(defun page-now ()
  "What the browser shows, without spaces."
  (demo-call '#:demiurge/console-web/hand '#:bare
             (demo-call '#:demiurge/console-web/hand '#:page-text
                        (demo-call '#:demiurge/console-web/hand '#:chrome))))

(defun plays-alike (package play)
  "PLAY, a function of what to do after each step, plays the script in PACKAGE."
  (if (not (browser-p))
      (skip "no Chrome, Chromium or Edge here")
      (multiple-value-bind (labels there) (play-in-terminal play)
        (multiple-value-bind (web-labels web-there missing) (play-in-browser play package)
          (ok (< 10 (length labels)))
          (ok (equal labels web-labels) "every step, in the same order")
          (ok (equal there web-there) "and the space has the same in it at the end")
          (ok (null missing) "the page shows all that the program says")))))

(deftest the-console-demo-in-a-browser
  (load-demo "console-web/hand.lisp" "console/script.lisp")
  (plays-alike '#:demiurge/console/demo
               (lambda (stage)
                 (demo-call '#:demiurge/console/demo '#:call-with-demo-space
                            (lambda (space)
                              (let ((run (demo-call '#:demiurge/console/demo '#:start space)))
                                (unwind-protect
                                     (demo-call '#:demiurge/console/demo '#:play space run
                                                (lambda (label told)
                                                  (funcall stage run (list label told))))
                                  (demo-call '#:demiurge/console/demo '#:finish run))))))))

(deftest the-drafts-demo-in-a-browser
  (load-demo "console-web/hand.lisp" "console-drafts/script.lisp")
  (plays-alike '#:demiurge/console-drafts/demo
               (lambda (stage)
                 (demo-call '#:demiurge/console-drafts/demo '#:play
                            (lambda (run label call told)
                              (funcall stage run (list label call told)))))))

(deftest the-assistant-demo-in-a-browser
  (load-demo "console-web/hand.lisp" "assistant/script.lisp")
  (plays-alike '#:demiurge/assistant/demo
               (lambda (stage)
                 (demo-call '#:demiurge/assistant/demo '#:play
                            (lambda (run label call)
                              (funcall stage run (list label call)))))))

(defun says (browser text)
  "Wait until the page says TEXT."
  (stack-browser:wait-for browser (format nil "document.body.innerText.includes(~a)"
                                          (json-protocol:encode text))
                          :timeout *patience*))

(deftest a-person-signs-in-with-a-browser
  (if (not (browser-p))
      (skip "no Chrome, Chromium or Edge here")
      (with-space (s)
        (fill-board s)
        (with-pages (wire s)
          (let ((url (page-url wire s "owner")))
            (stack-browser:with-browser (browser)
              (stack-browser:with-page-log (log browser)
                (stack-browser:navigate browser url)
                (stack-browser:type-text browser "ada-token" :selector "input")
                (stack-browser:click-element browser "button" :text "Sign in")
                (ok (says browser "That was not accepted here."))
                (stack-browser:type-text browser "owner-token" :selector "input")
                (stack-browser:click-element browser "button" :text "Sign in")
                (ok (says browser "You are owner."))
                (ok (equal (below url "") (stack-browser:eval-js browser "location.href"))
                    "no token in the address")
                (ok (equal "" (stack-browser:eval-js browser "document.cookie"))
                    "and no script of the page can read what lets in")
                (stack-browser:click-element browser "td" :text "cause")
                (testing "what somebody writes comes by itself, as text"
                  (dolist (text *hostile*)
                    (space:space-write s "claude" :cause text)
                    (ok (soon (lambda ()
                                (search (subseq (plain text) 0 12)
                                        (plain (stack-browser:eval-js browser "document.body.innerText")))))))
                  (ng (equal "ran" (stack-browser:eval-js browser "document.title"))))
                (testing "a reload needs no token"
                  (stack-browser:navigate browser url)
                  (ok (says browser "You are owner.")))
                (testing "signing out"
                  (stack-browser:navigate browser (below url "leave"))
                  (stack-browser:click-element browser "button" :text "Sign out")
                  (ok (says browser "Token or pairing code")))
                (testing "an open page goes when somebody takes its pairing back"
                  (stack-browser:type-text browser (app-wire:pair-member wire s "owner")
                                           :selector "input")
                  (stack-browser:click-element browser "button" :text "Sign in")
                  (ok (says browser "You are owner."))
                  (app-wire:unpair-member wire s "owner")
                  (ok (says browser "Token or pairing code")))
                (ok (null (mapcar #'stack-browser:page-error-text (stack-browser:page-log-errors log))))
                (ok (null (remove-if-not (lambda (text) (search "Content Security Policy" text))
                                         (mapcar #'stack-browser:console-message-text
                                                 (stack-browser:page-log-console log))))
                    "the page asked for nothing that its policy forbids"))))))))
