(in-package #:demiurge/console/tests)

;;; A row added with a form has the shape of the rows that are there (#216).

(defparameter *builds*
  "~%[[section]]~%key = \"builds\"~%relation = \"build\"~%fields = [\"day\", \"count\"]~%")

(defun builds (space)
  (space:space-read space "owner" :builds))

(defun save-builds (run space fields)
  "The person fills in FIELDS in the form that is open. Returns what builds is then."
  (let ((version (space:section-version space :builds)))
    (fill-form run fields)
    (until run "item-form" :test #'not)
    (loop repeat (* 20 *patience*)
          while (eql version (space:section-version space :builds))
          do (sleep 1/20))
    (builds space)))

(defun builds-after (space value fields)
  "What builds of SPACE is when the person filled in FIELDS in its form, and it was VALUE."
  (space:space-write space "owner" :builds value)
  (with-console (run space)
    (click-entry run "builds")
    (until run "heading \"builds\"")
    (press run "Change...")
    (save-builds run space fields)))

(defparameter *tuples* '(("Monday" 2) ("Thursday" 2)))
(defparameter *records* '((:day "Monday" :count 2) (:day "Thursday" :count 2)))

(defparameter *left-by-the-bug* '(("Monday" 2) ("Thursday" 2) (:day "Friday" :count 2)))

(deftest-parametrize a-row-is-added-in-the-shape-of-the-rows-there
    ((value fields expected)
     :ids ("tuples" "records" "mixed" "empty" "a field left empty" "longer rows"
           "and one taken out")
     (*tuples* '(:day "Friday" :count "2") '(("Monday" 2) ("Thursday" 2) ("Friday" 2)))
     (*records* '(:day "Friday" :count "2")
                '((:day "Monday" :count 2) (:day "Thursday" :count 2) (:day "Friday" :count 2)))
     (*left-by-the-bug* '(:day "Sunday" :count "1")
                        '(("Monday" 2) ("Thursday" 2) (:day "Friday" :count 2) ("Sunday" 1)))
     ('() '(:day "Friday" :count "2") '((:day "Friday" :count 2)))
     (*tuples* '(:day "Friday" :count "") '(("Monday" 2) ("Thursday" 2) ("Friday" nil)))
     ('(("Monday" 2 "ada")) '(:day "Friday" :count "2") '(("Monday" 2 "ada") ("Friday" 2 nil)))
     (*left-by-the-bug* '(:day "Friday" :count "2" :remove-2 t)
                        '(("Monday" 2) ("Thursday" 2) ("Friday" 2))))
  (with-space (s :extra *builds*)
    (ok (equal expected (builds-after s value fields)))))

(deftest an-item-that-is-not-there-gets-a-record
  (with-space (s :extra *builds*)
    (with-console (run s)
      (click-entry run "builds")
      (press run "Change...")
      (ok (equal '((:day "Friday" :count 2)) (save-builds run s '(:day "Friday" :count "2")))))))

(deftest all-rows-are-taken-out-and-one-is-added
  (with-space (s :extra *builds*)
    (space:space-write s "owner" :builds *tuples*)
    (with-console (run s)
      (click-entry run "builds")
      (press run "Change...")
      (ok (null (save-builds run s '(:day "" :count "" :remove-0 t :remove-1 t))))
      (until run "[main body detail value] (2 rows)" :test #'not)
      (press run "Change...")
      (ok (equal '((:day "Friday" :count 2)) (save-builds run s '(:day "Friday" :count "2")))
          "nobody can know what the rows were"))))

(deftest a-list-of-both-shapes-is-a-table
  (with-space (s :extra *builds*)
    (space:space-write s "owner" :builds *left-by-the-bug*)
    (with-console (run s)
      (ok (until run "Monday 2 · Thursday 2 · Friday 2"))
      (click-entry run "builds")
      (until run "heading \"builds\"")
      (ok (until run "Friday"))
      (ng (shows-p run "(:day"))
      (press run "Change...")
      (ok (until run "Take out: Friday 2")))))

(deftest what-is-no-list-of-rows-is-filled-in-as-lisp
  (with-space (s :extra *builds*)
    (dolist (value '(("Monday" "Thursday") 5 (("Monday" . 2))))
      (space:space-write s "owner" :builds value)
      (with-console (run s)
        (click-entry run "builds")
        (until run "heading \"builds\"")
        (press run "Change...")
        (ok (until run "What it should say, as Lisp data"))))))

(deftest a-correction-names-a-row-as-it-would-be
  (with-space (s :extra *builds*)
    (flet ((expected (fields)
             (space:space-write s "owner" :builds *tuples*)
             (with-console (run s)
               (click-entry run "builds")
               (until run "heading \"builds\"")
               (press run "This is wrong...")
               (fill-form run (list* :reason "One is missing." fields))
               (until run " is wrong: One is missing.")
               (getf (first (last (space:space-read s "owner" :rejections))) :expect))))
      (ok (equal '((:has ("Friday" 2))) (expected '(:expect "has" :day "Friday" :count "2"))))
      (ok (equal '((:is (("Friday" 2)))) (expected '(:expect "is" :day "Friday" :count "2")))))))

(deftest a-row-is-added-in-a-draft
  (let ((*drafts-manifest* (format nil "~a~?" *drafts-manifest* *builds* '())))
    (with-drafts (s)
      (space:space-write s "owner" :builds *tuples*)
      (with-console (run s)
        (new-draft run "One more")
        (until run "owner opened draft 1.")
        (item-in-draft run 1 "builds")
        (press run "Change it in the draft...")
        (person run (draft-form run 1) :submit '(:day "Friday" :count "2"))
        (ok (until run "owner changed builds in draft 1. The space is as it was."))
        (ok (equal '(("Monday" 2) ("Thursday" 2) ("Friday" 2))
                   (space:space-read (space:draft-space s 1) "owner" :builds)))
        (ok (equal *tuples* (builds s)))))))
