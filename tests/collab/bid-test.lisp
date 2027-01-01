(in-package #:demiurge/collab/tests)

;;; docs/SPACE-S10.md: members bid with the tool, experts by deriving a section.

(defun task-entry (space id)
  (find id (shown space :collab/tasks) :key (lambda (entry) (getf entry :id))))

(deftest members-bid-with-the-tool
  (with-collab (service space store) ()
    (flet ((call (&rest arguments)
             (multiple-value-bind (answer status) (apply #'collab-call service "t-win" arguments)
               (ok (eql 0 status) (first arguments))
               answer)))
      (call "task-call" "what=render" "asker=l1" "needs:={\"cores\":{\"at-least\":8}}" "by:=[\"cost\"]")
      (ok (eq :null (get-in (call "task-take" "lane=fast" "offers:={\"cores\":64}") "task"))
          "not for the first taker")
      (call "task-bid" "id:=1" "lane=a" "offers:={\"cores\":8}" "cost:=5")
      (call "task-bid" "id:=1" "lane=b" "offers:={\"cores\":4}" "cost:=1")
      (testing "the section shows the call and the bids"
        (let ((entry (task-entry space 1)))
          (ok (eq :bidding (getf entry :state)))
          (ok (equal '(:cost) (getf entry :by)))
          (ok (equal '(("a" 5) ("b" 1))
                     (mapcar (lambda (bid) (list (getf bid :lane) (getf bid :cost)))
                             (getf entry :bids))))))
      (testing "the gate decides who may ask for an award"
        (ok (equal "forbidden" (get-in (collab-call service "t-guest" "task-award" "id:=1" "lane=l1")
                                       "error")))
        (ok (eq :bidding (c:task-state (c:find-task store 1)))))
      (ok (equal "a" (get-in (call "task-award" "id:=1" "lane=l1") "task" "taker")))
      (ok (equal "a" (getf (task-entry space 1) :taker)))
      (ok (equal "cores" (get-in (aref (get-in (call "task-why" "id:=1" "lane=b") "unmet") 0)
                                 "key"))))))

(deftest bids-are-in-the-journal
  (with-space-store (space store)
    (c:call-for-bids store "t" "l1" :by '(:cost) :within 0)
    (c:place-bid store 1 "a" :offers '(:os "linux") :cost 2)
    (ok (= 1 (updates space (lambda () (c:place-bid store 1 "b" :cost 1))))
        "a bid and its notice are one event")
    (let* ((before (c:store-records store))
           (again (reopened space)))
      (ok (same-rows-p before (c:store-records again)))
      (ok (equal "b" (c:task-taker (c:award-task again 1 "anybody")))))))

;;; Experts

(defparameter *bidding-manifest*
  "[space]
name = \"bids-~a\"

[[member]]
name = \"owner\"
kind = \"person\"
roles = [\"owner\"]

[[member]]
name = \"collab\"
kind = \"service\"
roles = [\"collab\"]

[[tool]]
catalogue = \"collab\"

[[section]]
key = \"collab/hosts\"
[[section]]
key = \"collab/lanes\"
[[section]]
key = \"collab/reservations\"
[[section]]
key = \"collab/board\"
[[section]]
key = \"collab/tasks\"
relation = \"task\"
fields = [\"id\", \"state\", \"what\"]

[[section]]
key = \"prices\"
relation = \"price\"
fields = [\"what\", \"cost\"]

[[section]]
key = \"renderer/bids\"
relation = \"offer\"
fields = [\"task\", \"cost\", \"host\"]

[[expert]]
name = \"renderer\"
kind = \"rules\"
roles = [\"~a\"]
rules = \"bids.dl\"
watch = [\"collab/tasks\", \"prices\"]
sections = [\"renderer/bids\"]

[policy]
rules = \"space.policy\"
")

(defun call-with-bidding-space (function &key (role "expert"))
  (let ((dir (fresh-directory)))
    (write-file (merge-pathnames "space.toml" dir)
                (format nil *bidding-manifest* (incf *count*) role))
    (write-file (merge-pathnames "bids.dl" dir)
                "(rule priced (:offer ?id ?cost \"mac\") :- (:task ?id :bidding ?what) (:price ?what ?cost))")
    (write-file (merge-pathnames "space.policy" dir)
                "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id experts-derive :action write :resource \"renderer/*\")
  (permit :id experts-bid :action call :resource \"collab/task-bid\" :when (role expert))
  (permit :id mirror :action write :resource \"collab/*\" :when (role collab))
  (permit :id records :action write :resource \"member.collab/*\" :when (role collab))
  (default (forbid :id no-operator-rule)))")
    (let ((space (space:open-space (space:load-space dir))))
      (unwind-protect (funcall function space (collab:make-space-store space))
        (when (space:space-open-p space) (space:close-space space))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(defun bids (store id)
  (mapcar (lambda (bid) (list (c:bid-lane bid) (c:bid-cost bid)))
          (c:task-bids (c:find-task store id))))

(deftest an-expert-bids-by-rules
  (call-with-bidding-space
   (lambda (space store)
     (c:register-host store "mac" :offers '(:os "macos"))
     (let ((mount (collab:mount-collab space store :bids '(:renderer/bids))))
       (flet ((go-on ()
                (collab:refresh-collab-sections mount)
                (space:run-space space)))
         (space:space-write space "owner" :prices '((:what "film" :cost 3) (:what "still" :cost 1)))
         (c:call-for-bids store "film" "l1" :needs '(:os "macos") :by '(:cost))
         (c:call-for-bids store "music" "l1")
         (c:post-task store "film" "l1")
         (go-on)
         (ok (equal '(("renderer" 3)) (bids store 1)))
         (ok (null (bids store 2)) "no rule gives an offer")
         (ok (null (bids store 3)) "a task for the first taker")
         (ok (equal "renderer" (getf (first (getf (task-entry space 1) :bids)) :lane))
             "and the board shows it")
         (testing "nothing changed: no second bid"
           (let ((cursor (c:board-cursor store)))
             (go-on)
             (ok (= cursor (c:board-cursor store)))))
         (testing "another price is another bid, none takes it back"
           (space:space-write space "owner" :prices '((:what "film" :cost 5/2)))
           (space:run-space space)
           (ok (equal '(("renderer" 5/2)) (bids store 1)))
           (space:space-write space "owner" :prices '())
           (space:run-space space)
           (ok (null (bids store 1))))
         (testing "it wins against a member"
           (space:space-write space "owner" :prices '((:what "film" :cost 2)))
           (space:run-space space)
           (c:place-bid store 1 "l2" :offers '(:os "macos") :cost 4)
           (ok (equal "renderer" (c:task-taker (c:award-task store 1 "l1"))))
           (go-on)
           (ok (eq :taken (c:task-state (c:find-task store 1))))
           (ok (equal "renderer" (getf (task-entry space 1) :taker)) "and can see it"))
         (testing "an entry that is no bid is an error, and the others stand"
           (c:call-for-bids store "still" "l1")
           (c:call-for-bids store "film" "l1")
           (space:space-write space "owner" :prices '((:what "film" :cost 2) (:what "still" :cost -1)))
           (go-on)
           (ok (equal '(("renderer" 2)) (bids store 5)))
           (ok (null (bids store 4)))
           (ok (search "renderer/bids"
                       (princ-to-string (bb:blackboard-errors (space:space-board space)))))
           (testing "and the next run goes on"
             (space:space-write space "owner" :prices '((:what "still" :cost 1)))
             (space:run-space space)
             (ok (equal '(("renderer" 1)) (bids store 4)))
             (ok (null (bids store 5))))))))))

(deftest an-expert-needs-the-right-to-bid
  (call-with-bidding-space
   (lambda (space store)
     (let ((mount (collab:mount-collab space store :bids '(:renderer/bids))))
       (space:space-write space "owner" :prices '((:what "film" :cost 3)))
       (c:call-for-bids store "film" "l1")
       (collab:refresh-collab-sections mount)
       (space:run-space space)
       (ok (equal '(3) (mapcar (lambda (entry) (getf entry :cost))
                               (space:space-read space "owner" :renderer/bids)))
           "it may derive the section")
       (ok (null (bids store 1)) "and not bid")))
   :role "silent"))

(deftest a-section-that-no-expert-derives-is-refused
  (call-with-bidding-space
   (lambda (space store)
     (ok (handler-case (progn (collab:mount-collab space store :bids '(:prices)) nil)
           (collab:collab-bids-error (e) (eq :prices (collab:collab-bids-error-section e))))))))

(deftest bids-are-brought-after-a-reopen
  (call-with-bidding-space
   (lambda (space store)
     (c:call-for-bids store "film" "l1")
     ;; mounted without bids, as if the process ended before they were brought
     (collab:mount-collab space store)
     (space:space-write space "owner" :prices '((:what "film" :cost 3)))
     (space:run-space space)
     (ok (null (bids store 1)))
     (let ((again (reopened space)))
       (collab:mount-collab space again :bids '(:renderer/bids))
       (space:run-space space)
       (ok (equal '(("renderer" 3)) (bids again 1)))))))
