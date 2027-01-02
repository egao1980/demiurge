(in-package #:demiurge/collab/tests)

;;; docs/SPACE-S3.md

;;; The same tool

(deftest the-command-line-of-collab-mcp-works-against-a-space
  (with-collab (service space store) ()
    (multiple-value-bind (answer status)
        (collab-call service "t-win" "announce" "lane=l1" "host=h1" "repo=r1" "ttl:=600")
      (ok (eql 0 status))
      (ok (hash-table-p answer)))
    (ok (equal '("l1") (mapcar #'c:announcement-lane (c:list-announcements store))))
    (testing "a refusal of collab is the same tool error"
      (collab-call service "t-win" "reserve" "repo=r1" "version=1.0.0" "lane=l1")
      (multiple-value-bind (answer status)
          (collab-call service "t-win" "reserve" "repo=r1" "version=1.0.0" "lane=l2")
        (ok (eql 4 status))
        (ok (equal "version-held" (get-in answer "error")))))
    (testing "an op that is not one"
      (multiple-value-bind (answer status) (collab-call service "t-win" "no-such-op")
        (ok (eql 4 status))
        (ok (equal "unknown-op" (get-in answer "error")))))))

(deftest the-tool-is-the-one-of-collab-mcp
  (with-collab (service space store mount) ()
    (let ((ours (funcall (collab:collab-tool mount) (serve:space-service-server service)))
          (theirs (collab-mcp/tool:make-collab-tool store)))
      (ok (equal (mcp:mcp-tool-name theirs) (mcp:mcp-tool-name ours)))
      (ok (equal (mcp:mcp-tool-description theirs) (mcp:mcp-tool-description ours)))
      (ok (equalp (mcp:mcp-tool-input-schema theirs) (mcp:mcp-tool-input-schema ours))))))

(deftest the-handler-checks-the-arguments
  "collab-mcp 0.9.0: the schema has types, and the tool takes what collab-mcp takes."
  (with-collab (service space store) ()
    (testing "an object may come as its JSON text"
      (multiple-value-bind (answer status)
          (collab-call service "t-win" "task-post" "what=Run the suite" "asker=l1"
                       "needs={\"os\":\"macos\"}")
        (ok (eql 0 status))
        (ok (equal "macos" (get-in answer "task" "needs" "os")))))
    (testing "another string is the tool error of collab-mcp"
      (multiple-value-bind (answer status)
          (collab-call service "t-win" "task-post" "what=Run the suite" "asker=l1" "needs=macos")
        (ok (eql 4 status))
        (ok (equal "bad-arguments" (get-in answer "error")))))))

(deftest a-bare-call-and-health
  "What the shell scripts send: tools/call without initialize, and GET /health."
  (with-collab (service space store) ()
    (c:announce store "l1" "h1" :repo "r1" :ttl 600)
    (c:post-message store '(:lane "l1") :question "ready?")
    (let* ((url (serve:space-service-url service))
           (base (subseq url 0 (search "/mcp" url)))
           (request (mcp:json-object
                     "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                     "params" (mcp:json-object
                               "name" "collab"
                               "arguments" (mcp:json-object "op" "unread" "host" "h1")))))
      (call-with-http-client
       (lambda ()
         (ok (search "collab: 1 unread for lane l1"
                     (body-text
                      (http:post url
                                 :headers '(("content-type" . "application/json")
                                            ("accept" . "application/json, text/event-stream")
                                            ("authorization" . "Bearer t-win"))
                                 :content (json:encode request)))))
         (ok (eql 0 (search "demiurge "
                            (body-text (http:get (format nil "~a/health" base)))))))))))

;;; The gate

(deftest each-op-passes-the-gate
  (with-collab (service space store) ()
    (testing "a guest may list and nothing else"
      (ok (eql 0 (nth-value 1 (collab-call service "t-guest" "list"))))
      (dolist (op (remove "list" (collab-mcp/tool:collab-ops) :test #'string=))
        (multiple-value-bind (answer status) (collab-call service "t-guest" op)
          (ok (and (eql 4 status) (equal "forbidden" (get-in answer "error"))) op))))
    (testing "and changes nothing"
      (ok (eql 4 (nth-value 1 (collab-call service "t-guest" "post" "topic=everyone" "text=hi"))))
      (ok (zerop (c:board-cursor store))))
    (testing "another spelling of an op is no way around"
      (ok (equal "forbidden" (get-in (collab-call service "t-guest" "POST" "topic=everyone" "text=hi")
                                     "error"))))
    (testing "no member, no answer"
      (ok (eql 5 (nth-value 1 (collab-call service "t-nobody" "list")))))
    (testing "a closed space"
      (space:close-space space)
      (ok (equal "forbidden" (get-in (collab-call service "t-win" "list") "error"))))))

(defvar *gate-broken* nil)

(defmethod policy-protocol:evaluate-policy :before ((policy policy-protocol:layered-policy) request
                                                    &key &allow-other-keys)
  "No rule can be written that fails, so the test breaks the evaluation."
  (declare (ignore request))
  (when *gate-broken* (error "the gate is broken")))

(deftest an-error-in-the-gate-refuses
  (with-collab (service space store mount) ()
    (let* ((tool (funcall (collab:collab-tool mount) (serve:space-service-server service)))
           ;; in process: the wire asks policies of its own
           (result (let ((rpc-protocol:*rpc-principal* "win"))
                     (setf *gate-broken* t)
                     (unwind-protect
                          (funcall (mcp:mcp-tool-handler tool)
                                   (mcp:json-object "op" "post" "topic" "everyone" "text" "hi"))
                       (setf *gate-broken* nil)))))
      (ok (get-in result "isError"))
      (ok (equal "failed" (get-in result "structuredContent" "error")))
      (ok (zerop (c:board-cursor store))))))

(deftest an-op-can-need-a-person
  (with-collab (service space store) ()
    (c:post-message store :everyone :notice "keep me")
    (flet ((delete-it ()
             (let* ((answer nil)
                    (thread (bt2:make-thread
                             (lambda ()
                               (setf answer (multiple-value-list
                                             (collab-call service "t-win" "delete-message"
                                                          "cursor:=1")))))))
               (lambda () (bt2:join-thread thread) answer)))
           (asked ()
             (loop repeat 200
                   for approval = (first (space:space-approvals space "owner"))
                   when approval return approval
                   do (sleep 1/50))))
      (let* ((answer (delete-it))
             (approval (asked)))
        (ok (equal "collab/delete-message" (getf approval :resource)))
        (ok (c:find-message store 1))
        (space:answer-approval space "owner" (getf approval :id) :deny)
        (ok (equal "forbidden" (get-in (first (funcall answer)) "error")))
        (ok (c:find-message store 1)))
      (let ((answer (delete-it)))
        (space:answer-approval space "owner" (getf (asked) :id) :approve)
        (ok (eql 0 (second (funcall answer))))
        (ok (null (c:find-message store 1)))))))

;;; The sections

(deftest the-board-shows-the-records
  (with-collab (service space store) ()
    (ok (equal '(nil nil nil nil nil)
               (loop for (key) in collab:*collab-sections* collect (shown space key))))
    (flet ((call (&rest arguments)
             (ok (eql 0 (nth-value 1 (apply #'collab-call service "t-win" arguments)))
                 (first arguments))))
      (call "hello" "host=h1" "os=macos" "arch=arm64")
      (call "announce" "lane=l1" "host=h1" "repo=r1")
      (call "reserve" "repo=r1" "version=1.0.0" "lane=l1")
      (call "post" "topic=everyone" "text=hello" "author=l1")
      (call "task-post" "what=test it" "asker=l1")
      (ok (equal "h1" (getf (first (shown space :collab/hosts)) :id)))
      (ok (equal "l1" (getf (first (shown space :collab/lanes)) :lane)))
      (ok (equal "1.0.0" (getf (first (shown space :collab/reservations)) :version)))
      (ok (equal "hello" (getf (first (shown space :collab/board)) :text)))
      (ok (eq :open (getf (first (shown space :collab/tasks)) :state)))
      (ok (equal "collab" (space:section-author space :collab/board)))
      (testing "an op that changes them again"
        (call "task-take" "lane=l2" "host=h1" "id:=1")
        (ok (equal "l2" (getf (first (shown space :collab/tasks)) :taker)))
        (call "release" "lane=l1")
        (ok (null (shown space :collab/lanes)))))))

(deftest an-expired-record-goes-at-the-next-refresh
  (let ((now 1000))
    (with-collab (service space store mount) (:clock (lambda () now))
      (c:announce store "l1" "h1" :ttl 60)
      (collab:refresh-collab-sections mount)
      (ok (= 1060 (getf (first (shown space :collab/lanes)) :expires-at)))
      (incf now 100)
      (collab:refresh-collab-sections mount)
      (ok (null (shown space :collab/lanes))))))

(deftest only-the-newest-are-shown
  (with-collab (service space store mount) ()
    (dotimes (i 60)
      (c:post-message store :everyone :notice (format nil "m~d" (1+ i)))
      (let ((id (c:task-id (c:post-task store "do" "l1"))))
        (unless (= 1 id)
          (c:take-task store "l2" :id id)
          (c:report-result store id "l2" :pass))))
    (collab:refresh-collab-sections mount)
    (ok (= 50 (length (shown space :collab/board))))
    (ok (= (c:board-cursor store) (getf (first (last (shown space :collab/board))) :cursor)))
    (ok (= 51 (length (shown space :collab/tasks))) "and the open one")
    (ok (= 1 (getf (first (shown space :collab/tasks)) :id)))))

(deftest nobody-writes-the-records
  "Not the owner either: not as a member, on the board, or in a workspace, so a merge has
nothing of them."
  (with-collab (service space store) ()
    (collab-call service "t-win" "post" "topic=everyone" "text=hello")
    (let ((board (space:space-board space))
          (before (shown space :collab/board)))
      (dolist (member '("owner" "win"))
        (ok (signals (space:space-write space member :collab/board '()) 'space:space-forbidden))
        (ok (signals (space:with-space-member (space member)
                       (bb:write-section board :collab/board '()))
                     'space:space-forbidden))
        (let ((fork (bb:fork-workspace board (format nil "fork-~a" member))))
          (ok (signals (space:with-space-member (space member)
                         (bb:write-section (bb:workspace-blackboard fork) :collab/board '()))
                       'space:space-forbidden))
          (space:with-space-member (space member)
            (bb:merge-workspace fork))
          (ok (equal before (shown space :collab/board)) "the merge changed nothing")))
      (ok (and before (equal before (shown space :collab/board)))))))

(deftest a-space-that-does-not-declare-them-is-refused
  (let* ((dir (fresh-directory))
         (space (make-space dir :sections '(:collab/board)))
         (store (c:make-memory-store)))
    (unwind-protect
         (progn
           (c:register-host store "h1")
           (ok (signals (collab:mount-collab space store) 'space:space-forbidden)))
      (space:close-space space)
      (uiop:delete-directory-tree dir :validate t))))

(deftest mounted-again-after-a-reopen
  (with-collab (service space store) ()
    (collab-call service "t-win" "post" "topic=everyone" "text=hello")
    (space:close-space space)
    (space:open-space space)
    (ok (equal "hello" (getf (first (shown space :collab/board)) :text)))
    (c:post-message store :everyone :notice "while it was closed")
    (collab:mount-collab space store)
    (ok (= 2 (length (shown space :collab/board))))
    (ok (= 1 (count "collab-records" (space:space-accepted-policies space)
                    :key #'policy-protocol:policy-name :test #'equal)))))
