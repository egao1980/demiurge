(in-package #:demiurge/space/tests)

;;; Slice S5a (docs/SPACE-S5A.md): experts of kind function and the derived
;;; sections they keep current; the kind of an expert.toml knowledge source.

(defvar *calls* (list 0)
  "A box: how often the counting function of these tests ran.")

(defun ensure-functions ()
  (space:register-expert-function "s5a-count" #'length :effects :pure)
  (space:register-expert-function
   "s5a-status"
   (lambda (plan count) (format nil "~a: ~d open" plan count)))
  (space:register-expert-function
   "s5a-double" (lambda (n) (* 2 n)))
  (space:register-expert-function
   "s5a-counting"
   (lambda (value)
     (incf (car *calls*))
     (if (listp value) (length value) value)))
  (space:register-expert-function
   "s5a-fragile"
   (lambda (tasks)
     (when (member "boom" tasks :test #'equal)
       (error "no boom"))
     (length tasks))))

(defun section-entry (key &rest more-lines)
  (apply #'lines "[[section]]" (format nil "key = ~s" key) more-lines))

(defun function-entry (name function watch &optional section (roles '("deriver")))
  "An [[expert]] of kind function; WATCH is a list of section keys."
  (apply #'lines
         "[[expert]]"
         (format nil "name = ~s" name)
         "kind = \"function\""
         (format nil "roles = [~{~s~^, ~}]" roles)
         (format nil "function = ~s" function)
         (format nil "watch = [~{~s~^, ~}]" watch)
         (and section (list (format nil "section = ~s" section)))))

(defparameter *deriver-policy*
  (let ((head (1+ (position #\Newline *operator-policy*))))
    (concatenate 'string
                 (subseq *operator-policy* 0 head)
                 (lines "  (permit :id derivers-write :action write :when (role deriver))")
                 (subseq *operator-policy* head)))
  "The operator rules of the fixture space, and a role that may write: what an
expert writes is decided by the policy like any member's write.")

(defun function-space (root &rest entries)
  "The fixture space plus ENTRIES, loaded. Second value: its directory."
  (ensure-fixture-names)
  (ensure-functions)
  (let* ((name (unique "derived"))
         (dir (make-space-dir root name
                              (apply #'concatenate 'string
                                     (fixture-manifest name) entries)
                              "rules/space.policy" *deriver-policy*)))
    (values (space:load-space dir) dir)))

(defmacro with-open-space ((space form) &body body)
  `(let ((,space (space:open-space ,form)))
     (unwind-protect (progn ,@body)
       (space:close-space ,space))))

(defun settle (space)
  (space:run-space space :timeout 20))

(defun chained-space (root)
  "count derives from collab/tasks; status from plan and count."
  (function-space root
                  (section-entry "count")
                  (section-entry "status" "schema = \"string\"")
                  ;; status first: the order of the entries does not matter
                  (function-entry "stater" "s5a-status" '("plan" "count") "status")
                  (function-entry "counter" "s5a-count" '("collab/tasks") "count")))

(deftest a-derived-section-follows-its-inputs
  (with-space-root (root)
    (with-open-space (s (chained-space root))
      (settle s)
      (ok (not (bb:section-bound-p (space:space-board s) :count))
          "nothing to derive from yet")
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (settle s)
      (ok (eql 2 (space:space-read s "owner" :count)))
      (ok (not (bb:section-bound-p (space:space-board s) :status))
          "plan is missing")
      (space:space-write s "owner" :plan "Ship")
      (settle s)
      (ok (equal "Ship: 2 open" (space:space-read s "claude-win" :status)))
      (space:space-write s "claude-win" :collab/tasks '("c"))
      (settle s)
      (ok (equal "Ship: 3 open" (space:space-read s "owner" :status))
          "a change reaches a section derived from a derived one")
      (ok (equal "counter" (space:section-author s :count))))))

(deftest a-derived-section-goes-with-its-input
  (with-space-root (root)
    (with-open-space (s (chained-space root))
      (space:space-write s "owner" :collab/tasks '("a"))
      (space:space-write s "owner" :plan "Ship")
      (settle s)
      (ok (equal "Ship: 1 open" (space:space-read s "owner" :status)))
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :collab/tasks))
      (settle s)
      (ok (not (bb:section-bound-p (space:space-board s) :count)))
      (ok (not (bb:section-bound-p (space:space-board s) :status))))))

(deftest a-failing-function-leaves-no-stale-value
  (with-space-root (root)
    (with-open-space (s (function-space
                         root (section-entry "count")
                         (function-entry "fragile" "s5a-fragile" '("collab/tasks") "count")))
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (ok (eql 1 (space:space-read s "owner" :count)))
      (space:space-write s "owner" :collab/tasks '("boom"))
      (settle s)
      (ok (not (bb:section-bound-p (space:space-board s) :count)))
      (ok (bb:blackboard-errors (space:space-board s)) "the error is on the board's log"))))

(deftest a-derived-value-is-checked-against-the-schema
  (with-space-root (root)
    (with-open-space (s (function-space
                         root (section-entry "count" "schema = \"string\"")
                         (function-entry "counter" "s5a-count" '("collab/tasks") "count")))
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (ok (not (bb:section-bound-p (space:space-board s) :count)))
      (ok (bb:blackboard-errors (space:space-board s))))))

(deftest only-its-expert-writes-a-derived-section
  (with-space-root (root)
    (with-open-space (s (chained-space root))
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (let ((board (space:space-board s)))
        ;; stater is an expert of the same role as counter
        (dolist (member '("owner" "claude-win" "guest" "stater"))
          (ok (eq :forbid (effect s member :write :count)) member)
          (ok (refusal (lambda () (space:space-write s member :count 9)))
              (format nil "space-write by ~a" member)))
        (ok (eq :permit (effect s "counter" :write :count)))
        (ok (equal '(:forbid "derived-section" "instance")
                   (decide s "owner" :write :count)))
        (ok (search "derived-section"
                    (space:space-forbidden-explanation
                     (refusal (lambda () (space:space-write s "owner" :count 9))))))
        (ok (refusal (lambda ()
                       (space:with-space-member (s "owner")
                         (bb:write-section board :count 9))))
            "a raw write")
        (ok (refusal (lambda ()
                       (space:with-space-member (s "owner")
                         (bb:remove-section board :count))))
            "a removal")
        (ok (refusal (lambda ()
                       (space:call-with-space-expert
                        s "stater" (lambda () (bb:write-section board :count 9)))))
            "another expert, from its knowledge source")
        (ok (eq :permit (effect s "owner" :read :count)))
        (ok (eq :permit (effect s "owner" :write :collab/tasks)))
        (ok (eql 1 (bb:read-section board :count)))))))

(deftest a-function-expert-with-no-role-derives-nothing
  (with-space-root (root)
    (with-open-space (s (function-space
                         root (section-entry "count")
                         (function-entry "counter" "s5a-count" '("collab/tasks") "count" '())))
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (ok (not (bb:section-bound-p (space:space-board s) :count)))
      (ok (bb:blackboard-errors (space:space-board s)) "the refusal is on the board's log"))))

(deftest a-derived-section-is-shown-as-derived
  (with-space-root (root)
    (with-open-space (s (chained-space root))
      (ok (equal "counter" (space:section-derived-by s :count)))
      (ok (equal "stater" (space:section-derived-by s "status")))
      (ok (null (space:section-derived-by s :plan)))
      (ok (equal '((:section "status" :by "stater" :from ("plan" "count"))
                   (:section "count" :by "counter" :from ("collab/tasks")))
                 (getf (space:space-read s "owner" :space/manifest) :derived)))
      (let ((expert (find "counter" (space:space-experts s)
                          :key #'space:expert-entry-name :test #'string=)))
        (ok (equal "s5a-count" (space:expert-entry-function expert)))
        (ok (eq :count (space:expert-entry-section expert)))))))

(deftest a-function-expert-without-a-section-keeps-its-own-result
  (with-space-root (root)
    (with-open-space (s (function-space
                         root (function-entry "counter" "s5a-count" '("collab/tasks"))))
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (settle s)
      (ok (eql 2 (space:space-read s "owner" :expert.counter/result)))
      (ok (equal "counter" (space:section-derived-by s :expert.counter/result)))
      (ok (refusal (lambda () (space:space-write s "owner" :expert.counter/result 9)))))))

(deftest reopening-brings-derived-sections-up-to-date
  (with-space-root (root)
    (setf (car *calls*) 0)
    (multiple-value-bind (s dir)
        (function-space root (section-entry "count")
                        (function-entry "counter" "s5a-counting" '("collab/tasks") "count"))
      (space:open-space s)
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (settle s)
      (ok (eql 1 (car *calls*)))
      (space:space-write s "owner" :collab/tasks '("c"))
      ;; closed before the expert ran: count is behind in the journal
      (space:close-space s)
      (with-open-space (again (space:load-space dir))
        (ok (eql 2 (bb:read-section (space:space-board again) :count)))
        (settle again)
        (ok (eql 3 (bb:read-section (space:space-board again) :count)))
        (ok (equal "counter" (space:section-author again :count))))
      (ok (null (space:space-running-experts s))))))

(deftest an-equal-result-stops-the-recomputation
  (with-space-root (root)
    (setf (car *calls*) 0)
    (with-open-space (s (function-space
                         root (section-entry "count")
                         (function-entry "counter" "s5a-count" '("prompt") "count")
                         (function-entry "downstream" "s5a-counting" '("count"))))
      (space:space-write s "owner" :prompt '(1 2))
      (settle s)
      (space:space-write s "owner" :prompt '(3 4))
      (settle s)
      (ok (eql 2 (bb:read-section (space:space-board s) :expert.downstream/result)))
      (ok (eql 1 (car *calls*)) "count is 2 again: downstream does not run"))))

(deftest a-function-registered-again-is-used-from-then-on
  (with-space-root (root)
    (with-open-space (s (function-space
                         root (section-entry "count")
                         (function-entry "counter" "s5a-count" '("collab/tasks") "count")))
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (unwind-protect
           (progn
             (space:register-expert-function "s5a-count" (lambda (x) (+ 100 (length x))))
             (space:space-write s "owner" :collab/tasks '("b"))
             (settle s)
             (ok (eql 102 (bb:read-section (space:space-board s) :count))))
        (ensure-functions)))))

(defun load-refusal (&rest entries)
  "The report of the SPACE-MANIFEST-ERROR loading the fixture plus ENTRIES
signals, or NIL."
  (with-space-root (root)
    (handler-case (progn (apply #'function-space root entries) nil)
      (space:space-manifest-error (c) (princ-to-string c)))))

(deftest a-cycle-of-derived-sections-is-refused-at-load
  (let ((report (load-refusal
                 (section-entry "a") (section-entry "b") (section-entry "c")
                 (function-entry "ea" "s5a-double" '("c") "a")
                 (function-entry "eb" "s5a-double" '("a") "b")
                 (function-entry "ec" "s5a-double" '("plan" "b") "c"))))
    (ok (search "cycle" report))
    (ok (every (lambda (key) (search (format nil "~s" key) report)) '("a" "b" "c"))
        "it names the sections"))
  (ok (search "cycle" (load-refusal (section-entry "a")
                                    (function-entry "ea" "s5a-double" '("a") "a")))
      "a section derived from itself")
  (ok (search "cycle" (load-refusal
                       (function-entry "ea" "s5a-double" '("expert.ea/result"))))
      "through a result of its own")
  (ok (null (load-refusal
             (section-entry "a") (section-entry "b") (section-entry "c")
             (function-entry "ea" "s5a-double" '("plan") "a")
             (function-entry "eb" "s5a-double" '("a") "b")
             (function-entry "ec" "s5a-status" '("a" "b") "c")))
      "a diamond is no cycle"))

(deftest a-function-expert-entry-is-checked-at-load
  (flet ((entry (&rest key-lines)
           (apply #'lines "[[expert]]" "name = \"e\"" key-lines)))
    (ok (search "function" (load-refusal (entry "kind = \"function\""
                                                "watch = [\"plan\"]")))
        "no function")
    (ok (search "s5a-nowhere" (load-refusal (function-entry "e" "s5a-nowhere" '("plan"))))
        "a function nobody registered")
    (ok (search "watch" (load-refusal (function-entry "e" "s5a-count" '())))
        "nothing to watch")
    (ok (search "nosuch" (load-refusal (function-entry "e" "s5a-count" '("plan") "nosuch")))
        "an undeclared section")
    (ok (search "merge" (load-refusal (function-entry "e" "s5a-count" '("plan")
                                                      "collab/tasks")))
        "a section with a merge rule")
    (ok (search "result" (load-refusal (function-entry "e" "s5a-count" '("plan") "result")
                                       (function-entry "f" "s5a-count" '("prompt") "result")))
        "two experts for one section")
    (ok (search "function" (load-refusal (entry "kind = \"agent\""
                                                "function = \"s5a-count\"")))
        "the key on another kind")
    (ok (search "section" (load-refusal (entry "kind = \"agent\""
                                               "section = \"plan\"")))
        "the key on another kind")))

;;; The kind of a knowledge source in expert.toml

(defun load-ks (root &rest ks-lines)
  "The domain of an expert.toml with one knowledge source, named summer."
  (ensure-functions)
  (let ((name (unique "expert")))
    (demiurge:load-expert-config
     (write-text (merge-pathnames (format nil "~a.toml" name) root)
                 (concatenate 'string
                              (lines "[expert]" (format nil "name = ~s" name)
                                     "catalogue = \"cl-dev\"" "" "[[ks]]" "name = \"summer\"")
                              (apply #'lines ks-lines)))
     :llm (recording-backend (list nil)))))

(deftest an-expert-toml-knowledge-source-has-the-kind-it-names
  (with-space-root (root)
    (let* ((domain (load-ks root "kind = \"function\"" "function = \"s5a-status\""
                            "watch = \"(:plan :count)\"" "result-key = \"status\""))
           (ks (first (demiurge:expert-ks-set domain))))
      (ok (typep ks 'space:function-ks))
      (ok (equal "Ship: 2 open"
                 (bb:read-section (demiurge:run-expert domain :trigger '(:plan "Ship" :count 2))
                                  :status))))
    (ok (demiurge:agent-ks-p (first (demiurge:expert-ks-set (load-ks root)))) "the default")
    (ok (demiurge:agent-ks-p (first (demiurge:expert-ks-set
                                     (load-ks root "kind = \"agent-ks\"")))))
    (ok (demiurge:agent-ks-p (first (demiurge:expert-ks-set
                                     (load-ks root "kind = \"agent\"")))))))

(deftest an-expert-toml-knowledge-source-of-an-unknown-kind-is-an-error
  (with-space-root (root)
    (flet ((report (&rest ks-lines)
             (handler-case (progn (apply #'load-ks root ks-lines) nil)
               (demiurge:invalid-expert (c) (princ-to-string c)))))
      (ok (search "oracle" (report "kind = \"oracle\"")))
      (ok (search "function" (report "kind = \"function\"")) "no function")
      (ok (search "s5a-nowhere" (report "kind = \"function\"" "function = \"s5a-nowhere\"")))
      (ok (search "instructions" (report "kind = \"function\"" "function = \"s5a-count\""
                                         "instructions = \"Count.\""))
          "a key only an agent reads")
      (ok (search "function" (report "function = \"s5a-count\""))
          "a function on an agent"))))

(deftest a-function-knowledge-source-survives-the-bundle-manifest
  (with-space-root (root)
    (let* ((domain (load-ks root "kind = \"function\"" "function = \"s5a-count\""
                            "watch = \"(:tasks)\"" "result-key = \"n\""))
           (def (first (demiurge/bundle:expert-bundle-manifest-ks-definitions
                        (demiurge/bundle:assemble-manifest domain)))))
      (ok (equal "function" (demiurge/bundle:bundle-ks-definition-kind def)))
      (ok (equal "s5a-count" (demiurge/bundle:bundle-ks-definition-function def)))
      (ok (equal "n" (demiurge/bundle:bundle-ks-definition-result-key def))))))
