(in-package #:demiurge/images/tests)

;;; A member's image on the other end (docs/IMAGES.md, section 3). The client runs in this
;;; image here: what it may is decided by the token, and by the gate over there.

(defmacro with-member ((space member &key rules service token) &body body)
  "BODY with SPACE served to MEMBER alone and joined."
  (let ((service (or service (gensym "SERVICE"))) (token (or token (gensym "TOKEN"))))
    `(with-images (,space :rules ,rules)
       (multiple-value-bind (,service ,token)
           (serve:serve-member ,space ,member :approval-timeout 1)
         (unwind-protect
              (let (client:*space* client:*me* client:*item*)
                (client:join-space :url (serve:space-service-url ,service) :token ,token)
                ,@body)
           (serve:stop-serving-spaces ,service))))))

(deftest what-the-gate-refuses-from-afar
  (with-member (s "ada")
    (space:space-write s "owner" "report" "from the owner")
    (ok (equal "from the owner" (client:read-item "report")))
    (testing "a write is refused with the words of the policy"
      (let ((condition (handler-case (client:write-item "mine" "report")
                         (client:refused (condition) condition))))
        (ok (typep condition 'client:refused))
        (ok (equal "write" (client:refused-operation condition)))
        (ok (equal "report" (client:refused-item condition)))
        (ok (search "no-operator-rule" (client:refused-reason condition))))
      (ok (signals (client:space-remove client:*space* client:*me* "report") 'client:refused))
      (ok (signals (client:space-write client:*space* client:*me* "space/evaluation" 1)
                   'client:refused))
      (ok (equal "from the owner" (space:space-read s "owner" "report"))))
    (testing "its restarts"
      (let ((times 0))
        (ok (eq :given (handler-bind ((client:refused
                                        (lambda (condition)
                                          (declare (ignore condition))
                                          (if (< (incf times) 3)
                                              (invoke-restart 'client:retry)
                                              (invoke-restart 'use-value :given)))))
                         (client:write-item "mine" "report"))))
        (ok (eql 3 times))))
    (testing "nobody is named but who asks"
      (ok (signals (client:space-write client:*space* "owner" "report" "as her")
                   'client:not-you))
      (ok (signals (client:space-read client:*space* "owner" "report") 'client:not-you)))
    (testing "the remote board has the same gate"
      (client:with-space-board (board)
        (ok (equal "from the owner" (bb:read-section board :report)))
        (ok (signals (bb:write-section board :report "mine") 'bb:section-write-refused))))))

(deftest a-member-writes-from-afar
  (with-member (s "owner")
    (ok (equal '(1 "two" :three)
               (client:space-write client:*space* client:*me* "report" '(1 "two" :three))))
    (ok (equal '(1 "two" :three) (space:space-read s "owner" "report")))
    (ok (equal "owner" (space:section-author s :report)) "the record says who")
    (ok (equal '("report") (mapcar #'client:object-name (client:items))))
    (testing "the open item"
      (client:select-item "report")
      (ok (equal '(1 "two" :three) (client:read-item)))
      (client:write-item "short")
      (ok (equal "short" (space:space-read s "owner" "report")))
      (client:select-item nil)
      (ok (signals (client:read-item) 'client:client-error)))
    (testing "objects print as what they are"
      (ok (equal "#<item report>" (prin1-to-string (client:find-item "report"))))
      (ok (equal "(#<item report>)" (prin1-to-string (client:items))))
      (destructuring-bind ((item by value) &rest more) (client:happened :item "report")
        (ok (equal "report" (client:object-name item)))
        (ok (equal '("owner" "short") (list by value)))
        (ok (eql 1 (length more)))))
    (ok (null (client:requests)))
    (ok (null (client:suggestions)))
    (ok (null (client:helpers)))
    (ok (signals (client:call-space client:*space* "no-such-op") 'client:client-error))
    (client:space-remove client:*space* client:*me* "report")
    (ok (eq :none (client:space-read client:*space* client:*me* "report" :default :none)))))

(deftest the-token-is-for-one-endpoint
  (let ((url nil) (old nil))
    (with-member (s "owner" :service service :token token)
      (setf url (serve:space-service-url service) old token)
      (ok (<= 40 (length token)))
      (ng (search token (prin1-to-string client:*space*)) "it does not print")
      (ok (signals (client:join-space :url url :token "another") 'error))
      (multiple-value-bind (service other) (serve:serve-member s "ada")
        (unwind-protect
             (progn
               (ok (string/= token other) "each endpoint has its own")
               (ok (signals (client:join-space :url (serve:space-service-url service)
                                               :token token)
                            'error)))
          (serve:stop-serving-spaces service)))
      (ok (signals (serve:serve-member s "nobody") 'error)))
    (ok (signals (client:join-space :url url :token old) 'error) "and ends with it")))
