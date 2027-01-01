(in-package #:demiurge/space/tests)

;;; Slice S5c (docs/SPACE-S5C.md): sections as facts, experts of kind rules,
;;; retraction, stale entries and queries.

(defparameter *clash-rules*
  (lines "(rule one-lane-per-version (:clash ?system ?version ?a ?b)"
         "      :- (:reservation ?system ?version ?a) (:reservation ?system ?version ?b)"
         "         (< ?a ?b) (not (:allowed ?system)))"))

(defun rules-entry (name watch sections &key (file "rules/test.dl") (roles '("deriver")))
  "An [[expert]] of kind rules."
  (lines "[[expert]]"
         (format nil "name = ~s" name)
         "kind = \"rules\""
         (format nil "roles = [~{~s~^, ~}]" roles)
         (format nil "rules = ~s" file)
         (format nil "watch = [~{~s~^, ~}]" watch)
         (format nil "sections = [~{~s~^, ~}]" sections)))

(defun rules-space (root rules &rest entries)
  "The fixture space plus ENTRIES, with the text RULES in rules/test.dl, loaded.
Second value: its directory."
  (ensure-fixture-names)
  (ensure-functions)
  (let* ((name (unique "s5c"))
         (dir (make-space-dir root name
                              (apply #'concatenate 'string (fixture-manifest name) entries)
                              "rules/space.policy" *deriver-policy*
                              "rules/test.dl" rules)))
    (values (space:load-space dir) dir)))

(defun reservations-entry ()
  (section-entry "reservations" "relation = \"reservation\""
                 "fields = [\"system\", \"version\", \"lane\"]"))

(defun clashes-entry ()
  (section-entry "clashes" "relation = \"clash\""
                 "fields = [\"system\", \"version\", \"first\", \"second\"]"))

(defun clash-space (root)
  "clashes derives from reservations and allowed; note is an agent's."
  (rules-space root *clash-rules*
               (reservations-entry)
               (section-entry "allowed" "relation = \"allowed\"")
               (clashes-entry)
               (section-entry "note")
               (rules-entry "clash-finder" '("reservations" "allowed") '("clashes"))))

(defun reservation (lane &optional (version "1.0") (system "demiurge"))
  (list :system system :version version :lane lane))

(defun reserve (space &rest lanes)
  "The LANES hold version 1.0 of demiurge, and nobody else holds anything."
  (space:space-write space "owner" :reservations (mapcar #'reservation lanes)))

(defparameter *mac-and-win*
  '((:system "demiurge" :version "1.0" :first "mac" :second "win")))

(defun board-value (space key)
  (bb:read-section (space:space-board space) key :default :gone))

(defun journal-length (space)
  (length (task-protocol:journal-events
           (blackboard-journal:board-journal (space:space-board space))
           (blackboard-journal:board-journal-task (space:space-board space)))))

;;; Conclusions

(deftest a-conclusion-is-there-while-its-facts-are
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (settle s)
      (ok (eq :gone (board-value s :clashes)) "no facts, no conclusion")
      (reserve s "mac" "win")
      (settle s)
      (ok (equal *mac-and-win* (board-value s :clashes)))
      (ok (eq :derived (space:entry-origin s :clashes)))
      (ok (equal "clash-finder" (space:section-author s :clashes)))
      (reserve s "mac")
      (settle s)
      (ok (eq :gone (board-value s :clashes)) "retracted")
      (ok (null (bb:blackboard-errors (space:space-board s)))))))

(deftest a-conclusion-goes-when-a-section-is-removed
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (reserve s "mac" "win")
      (settle s)
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :reservations))
      (settle s)
      (ok (eq :gone (board-value s :clashes))))))

(deftest a-rule-may-rest-on-what-is-not-there
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (reserve s "mac" "win")
      (settle s)
      (space:space-write s "owner" :allowed '("demiurge"))
      (settle s)
      (ok (eq :gone (board-value s :clashes)))
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :allowed))
      (settle s)
      (ok (equal *mac-and-win* (board-value s :clashes))))))

(deftest conclusions-and-retractions-survive-a-reopen
  (with-space-root (root)
    (multiple-value-bind (s dir) (clash-space root)
      (space:open-space s)
      (reserve s "mac" "win")
      (settle s)
      (space:close-space s)
      (with-open-space (again (space:load-space dir))
        (ok (equal *mac-and-win* (board-value again :clashes)) "before anything ran")
        (let ((why (space:entry-justification again :clashes))
              (steps (journal-length again)))
          (settle again)
          (ok (= steps (journal-length again)) "nothing is written again")
          (ok (equal why (space:entry-justification again :clashes))))
        ;; closed before the expert ran: the next opening catches up
        (reserve again "mac"))
      (with-open-space (again (space:load-space dir))
        (settle again)
        (ok (eq :gone (board-value again :clashes))))
      (with-open-space (again (space:load-space dir))
        (ok (eq :gone (board-value again :clashes)) "the retraction is in the journal")))))

(deftest rules-build-on-derived-sections
  (with-space-root (root)
    (let* ((edges '("edges" "relation = \"edge\"" "fields = [\"from\", \"to\"]"))
           (reach '("reach" "relation = \"reach\"" "fields = [\"from\", \"to\"]"))
           (s (rules-space root
                           (lines "(rule direct (:reach ?a ?b) :- (:edge ?a ?b))"
                                  "(rule further (:reach ?a ?c) :- (:edge ?a ?b) (:reach ?b ?c))")
                           (apply #'section-entry edges)
                           (apply #'section-entry reach)
                           (section-entry "size")
                           (rules-entry "closer" '("edges") '("reach"))
                           (function-entry "sizer" "s5a-count" '("reach") "size"))))
      (with-open-space (s s)
        (space:space-write s "owner" :edges '((:from "b" :to "c") (:from "a" :to "b")))
        (settle s)
        (ok (equal '((:from "a" :to "b") (:from "a" :to "c") (:from "b" :to "c"))
                   (board-value s :reach))
            "a recursive rule, sorted")
        (ok (eql 3 (board-value s :size)) "a function expert over conclusions")
        (ok (equal '(:fact ("reach" "a" "c") :rules ("further" "direct")
                     :facts (("edge" "a" "b") ("edge" "b" "c")))
                   (second (getf (space:entry-justification s :reach) :because))))
        (space:space-write s "owner" :edges '((:from "a" :to "b")))
        (settle s)
        (ok (equal '((:from "a" :to "b")) (board-value s :reach)))
        (ok (eql 1 (board-value s :size)))
        (space:space-write s "owner" :edges '())
        (settle s)
        (ok (eq :gone (board-value s :reach)))
        (ok (eq :gone (board-value s :size)) "and what was computed from them")))))

;;; Why

(deftest a-conclusion-names-its-rule-and-its-facts
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (space:space-write s "owner" :allowed '("other"))
      (reserve s "mac" "win")
      (settle s)
      (ok (equal '((:fact ("clash" "demiurge" "1.0" "mac" "win")
                    :rules ("one-lane-per-version")
                    :facts (("reservation" "demiurge" "1.0" "mac")
                            ("reservation" "demiurge" "1.0" "win"))))
                 (getf (space:entry-justification s :clashes) :because)))
      (ok (equal '(("reservations" t) ("allowed" t)) (reasons s :clashes :from))
          "the section read by a NOT too")
      (ok (equal '("clashes") (space:entry-dependents s :reservations)))
      (ok (null (getf (space:entry-justification s :reservations) :because))))))

(deftest from-has-only-what-the-rules-used-read
  (with-space-root (root)
    (with-open-space (s (rules-space root
                                     (lines "(rule (:warning ?x) :- (:red ?x))"
                                            "(rule (:warning ?x) :- (:blue ?x))")
                                     (section-entry "reds" "relation = \"red\"")
                                     (section-entry "blues" "relation = \"blue\"")
                                     (section-entry "warnings" "relation = \"warning\"")
                                     (rules-entry "e" '("reds" "blues") '("warnings"))))
      (space:space-write s "owner" :reds '("fire"))
      (space:space-write s "owner" :blues '())
      (settle s)
      (ok (equal '("fire") (board-value s :warnings)))
      (ok (equal '(("reds" t)) (reasons s :warnings :from)))
      (ok (equal '(("warning"))
                 (mapcar (lambda (reason) (getf reason :rules))
                         (getf (space:entry-justification s :warnings) :because)))
          "a rule with no name has that of its relation"))))

(deftest from-has-what-a-not-over-a-conclusion-rests-on
  (with-space-root (root)
    (with-open-space (s (rules-space root
                                     (lines "(rule taken (:taken ?x) :- (:lane ?x))"
                                            "(rule free (:free ?x) :- (:task ?x) (not (:taken ?x)))")
                                     (section-entry "tasks" "relation = \"task\"")
                                     (section-entry "lanes" "relation = \"lane\"")
                                     (section-entry "free" "relation = \"free\"")
                                     (rules-entry "e" '("tasks" "lanes") '("free"))))
      (space:space-write s "owner" :tasks '("a" "b"))
      (space:space-write s "owner" :lanes '("b"))
      (settle s)
      (ok (equal '("a") (board-value s :free)))
      (ok (equal '(("tasks" t) ("lanes" t)) (reasons s :free :from))))))

(deftest the-same-conclusion-from-new-facts-is-not-written-again
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (reserve s "mac" "win")
      (settle s)
      (space:space-write s "claude-win" :collab/tasks '("sort it out") :support '(:clashes))
      (let ((event (event-of s :clashes)))
        (space:space-write s "owner" :reservations
                           (list (reservation "win") (reservation "mac")
                                 (reservation "linux" "2.0")))
        (ok (member "collab/tasks" (space:stale-entries s) :test #'string=)
            "until the expert ran")
        (settle s)
        (ok (eql event (event-of s :clashes)))
        (ok (equal '(("reservations" t)) (reasons s :clashes :from)))
        (ok (null (space:stale-entries s)))))))

;;; What rested on a conclusion

(deftest what-rests-on-a-retracted-conclusion-is-stale-for-its-author
  (with-space-root (root)
    (multiple-value-bind (s dir) (clash-space root)
      (space:open-space s)
      (reserve s "mac" "win")
      (settle s)
      (space:space-write s "claude-win" :collab/tasks '("ask mac") :support '(:clashes))
      (space:space-write s "owner" :note "waiting" :support '(:collab/tasks))
      (ok (null (space:stale-entries s)))
      (reserve s "mac")
      (settle s)
      (call-reopening
       s dir
       (lambda (s)
         (ok (equal '("collab/tasks" "note") (space:stale-entries s))
             "what rests on a stale entry is stale")
         (ok (equal '("collab/tasks") (space:stale-entries s :author "claude-win")))
         (ok (equal '("ask mac") (board-value s :collab/tasks)) "it is not withdrawn")))
      (with-open-space (s (space:load-space dir))
        (space:space-write s "claude-win" :collab/tasks '("ask mac"))
        (ok (null (space:stale-entries s :author "claude-win")) "written again")
        (ok (equal '("note") (space:stale-entries s :author "owner")))))))

;;; The gate and failures

(deftest a-rules-expert-writes-through-the-gate
  (with-space-root (root)
    (with-open-space (s (rules-space root *clash-rules*
                                     (reservations-entry)
                                     (section-entry "allowed" "relation = \"allowed\"")
                                     (clashes-entry)
                                     (rules-entry "clash-finder" '("reservations" "allowed")
                                                  '("clashes") :roles '())))
      (reserve s "mac" "win")
      (settle s)
      (ok (eq :gone (board-value s :clashes)) "no role, no conclusion")
      (ok (bb:blackboard-errors (space:space-board s)))
      (ok (signals (space:space-write s "owner" :clashes '()) 'space:space-forbidden)
          "only its expert writes it"))))

(deftest what-cannot-be-projected-leaves-no-stale-conclusion
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (reserve s "mac" "win")
      (settle s)
      (space:space-write s "owner" :reservations (list (reservation '("mac" "win"))))
      (settle s)
      (ok (eq :gone (board-value s :clashes)))
      (ok (bb:blackboard-errors (space:space-board s)))
      (let ((refused (handler-case (space:space-query s "owner" '(:reservation ?s ?v ?l))
                       (space:section-projection-error (c) c))))
        (ok (equal "reservations" (space:section-projection-error-key refused)))
        (ok (equal '("mac" "win") (space:section-projection-error-value refused))))
      (reserve s "mac" "win")
      (settle s)
      (ok (equal *mac-and-win* (board-value s :clashes)) "and it recovers"))))

;;; Queries

(deftest-parametrize a-value-is-projected-by-its-section
    ((value facts)
     :ids ("a list of records" "one record" "a missing field" "another field"
           "a hash table" "a vector" "nothing")
     ('((:from 1 :to 2) (:from 2 :to 3)) '((1 2) (2 3)))
     ('(:from 1 :to 2) '((1 2)))
     ('((:from 1)) '((1 :none)))
     ('((:from 1 :to 2 :by ("x"))) '((1 2)))
     ((let ((table (make-hash-table :test 'equal)))
        (setf (gethash "From" table) "a"
              (gethash "to" table) 0.5d0)
        (list table))
      '(("a" 1/2)))
     ((vector '(:from 1 :to 2)) '((1 2)))
     ('() '()))
  (with-space-root (root)
    (with-open-space (s (rules-space root ""
                                     (section-entry "edges" "relation = \"edge\""
                                                    "fields = [\"from\", \"to\"]")))
      (space:space-write s "owner" :edges value)
      (ok (equal facts (mapcar (lambda (solution) (mapcar #'cdr solution))
                               (space:space-query s "owner" '(:edge ?from ?to))))))))

(deftest a-member-queries-the-board-by-pattern
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (space:space-write s "owner" :reservations
                         (list (reservation "mac") (reservation "win")
                               (reservation "linux" "2.0")))
      (settle s)
      (ok (equal '(((?lane . "linux")))
                 (space:space-query s "owner"
                                    '(and (:reservation "demiurge" "2.0" ?lane)
                                      (not (:clash "demiurge" "2.0" "mac" "win")))))
          "over derived sections too")
      (ok (equal '(((?version . "2.0")))
                 (space:space-query s "claude-win"
                                    '(:reservation "demiurge" ?version "linux"))))
      (ok (eql 2 (length (space:space-query s "owner" '(:reservation ?s ?v ?l) :limit 2)))))))

(deftest a-query-passes-the-gate
  (with-space-root (root)
    (with-open-space (s (rules-space root ""
                                     (section-entry "secrets/keys" "relation = \"key\"")
                                     (section-entry "users" "relation = \"user\"")))
      (space:space-write s "owner" :secrets/keys '("k"))
      (space:space-write s "owner" :users '("u"))
      (ok (space:space-query s "owner" '(:key ?k)))
      (ok (space:space-query s "claude-win" '(:user ?u)))
      (ok (signals (space:space-query s "claude-win" '(and (:user ?u) (not (:key ?u))))
                   'space:space-forbidden))
      (ok (signals (space:space-query s "guest" '(:user ?u)) 'space:space-forbidden)))))

(deftest-parametrize a-query-over-nothing-is-an-error
    ((pattern) :ids ("unknown relation" "inside not" "number of arguments")
     ('(:nosuch ?x))
     ('(and (:allowed ?x) (not (:nosuch ?x))))
     ('(:allowed ?x ?y)))
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (ok (signals (space:space-query s "owner" pattern) 'space:invalid-space-query)))))

;;; The manifest

(deftest relations-and-rules-are-shown
  (with-space-root (root)
    (with-open-space (s (clash-space root))
      (let ((manifest (space:space-read s "guest" :space/manifest))
            (section (space:find-section s :reservations))
            (expert (first (space:space-experts s))))
        (ok (eq :reservation (space:section-relation section)))
        (ok (equal '(:system :version :lane) (space:section-fields section)))
        (ok (null (space:section-relation (space:find-section s :plan))))
        (ok (equal '(:clashes) (space:expert-entry-sections expert)))
        (ok (equal "clash-finder" (space:section-derived-by s :clashes)))
        (ok (equal '((:section "clashes" :by "clash-finder" :from ("reservations" "allowed")))
                   (getf manifest :derived)))
        (ok (equal '((:section "reservations" :relation "reservation"
                      :fields ("system" "version" "lane"))
                     (:section "allowed" :relation "allowed" :fields nil))
                   (subseq (getf manifest :relations) 0 2)))))))

(defun rules-refusal (rules &rest entries)
  "The report of the SPACE-MANIFEST-ERROR loading ENTRIES with RULES, or NIL."
  (with-space-root (root)
    (handler-case (progn (apply #'rules-space root rules entries) nil)
      (space:space-manifest-error (c) (princ-to-string c)))))

(defun ab-refusal (rules &rest entries)
  "RULES-REFUSAL with the sections as (relation a) and bs (relation b) and an
expert from as to bs, unless ENTRIES are given."
  (apply #'rules-refusal rules
         (section-entry "as" "relation = \"a\"")
         (section-entry "bs" "relation = \"b\"")
         (or entries (list (rules-entry "e" '("as") '("bs"))))))

(deftest-parametrize a-rules-file-is-checked-at-load
    ((rules part)
     :ids ("good" "does not read" "runs no code" "no rule" "unsafe" "unstratifiable"
           "unknown relation" "arguments" "a plain symbol" "derives its input"
           "nothing for the section" "a constraint" "in an aggregate")
     ("(rule (:b ?x) :- (:a ?x))" nil)
     ("(rule (:b ?x) :- (:a ?x)" "test.dl")
     ("(rule (:b #.(error \"ran\")) :- (:a ?x))" "test.dl")
     ("(:b 1)" "does not load")
     ("(rule (:b ?y) :- (:a ?x))" "test.dl")
     ("(rule (:b ?x) :- (:a ?x) (not (:b ?x)))" "test.dl")
     ("(rule (:b ?x) :- (:a ?x) (:c ?x))" "\"c\"")
     ("(rule (:b ?x) :- (:a ?x ?y))" "argument")
     ("(rule (:b ?x) :- (:a ?x) (= ?x open))" "open")
     ("(rule (:b ?x) :- (:a ?x)) (rule (:a 1) :- (:b 2))" "\"a\"")
     ("(rule (:c ?x) :- (:a ?x))" "\"bs\"")
     ("(rule :- (:a ?x))" "test.dl")
     ("(rule (:b ?n) :- (aggregate :count ?n (:z ?x)))" "\"z\""))
  (let ((report (ab-refusal rules)))
    (ok (if part (and report (search part report)) (null report))
        (princ-to-string report))))

(deftest a-rules-expert-entry-is-checked-at-load
  (let ((good "(rule (:b ?x) :- (:a ?x))"))
    (flet ((entry (&rest key-lines)
             (apply #'lines "[[expert]]" "name = \"e\"" key-lines))
           (refused (part &rest entries)
             (let ((report (apply #'ab-refusal good entries)))
               (ok (and report (search part report)) (princ-to-string report)))))
      (refused "rules" (entry "kind = \"rules\"" "watch = [\"as\"]" "sections = [\"bs\"]"))
      (refused "watch" (rules-entry "e" '() '("bs")))
      (refused "sections" (rules-entry "e" '("as") '()))
      (refused "nofile" (rules-entry "e" '("as") '("bs") :file "rules/nofile.dl"))
      (refused "nosuch" (rules-entry "e" '("nosuch") '("bs")))
      (refused "relation" (rules-entry "e" '("plan") '("bs")))
      (refused "nosuch" (rules-entry "e" '("as") '("nosuch")))
      (refused "merge" (section-entry "cs" "relation = \"b\"" "merge = \"union\"")
               (rules-entry "e" '("as") '("cs")))
      (refused "bs" (rules-entry "e" '("as") '("bs")) (rules-entry "f" '("as") '("bs")))
      (refused "sections" (entry "kind = \"agent\"" "sections = [\"bs\"]"))
      (refused "cycle" (rules-entry "e" '("as") '("bs"))
               (function-entry "f" "s5a-count" '("bs") "as")))))

(deftest a-relation-is-checked-at-load
  (flet ((refused (part &rest entries)
           (let ((report (apply #'rules-refusal "" entries)))
             (ok (and report (search part report)) (princ-to-string report)))))
    (refused "relation" (section-entry "x" "fields = [\"a\"]"))
    (refused "not" (section-entry "x" "relation = \"not\""))
    (refused "fields" (section-entry "x" "relation = \"r\"" "fields = [\"a\", \"A\"]"))
    (refused "fields" (section-entry "x" "relation = \"r\"")
             (section-entry "y" "relation = \"r\"" "fields = [\"a\", \"b\"]")))
  (ok (null (rules-refusal "" (section-entry "x" "relation = \"r\"")
                           (section-entry "y" "relation = \"r\"")))))
