(in-package #:demiurge/space/tests)

;;; Fixes after the review of slice S1: experts of kind agent that do not
;;; start, wrapped knowledge sources, and tool grants.

(defun recording-agent-ks (name record)
  (demiurge:make-agent-ks
   :name name
   :agent (agent:make-ai-agent :name (string-downcase name)
                               :backend (recording-backend record))))

(deftest skipping-a-missing-domain-leaves-the-expert-out
  (with-space-root (root)
    (let ((s (agent-space root (unique "absent-domain"))))
      (handler-bind ((demiurge:unknown-expert #'demiurge:invoke-skip))
        (space:open-space s))
      (ok (space:space-open-p s))
      (ok (null (space:space-running-experts s)) "nothing was registered: it is not running")
      (space:close-space s))))

;;; A start that fails midway: the core keeps no row for the board, so a
;;; board nobody uses any more is garbage. (Checked on a failed open only: a
;;; board that was journaled is kept by blackboard-journal.)

(defvar *probed-board* nil
  "A weak pointer to the board the :S1-BOARD-PROBE expert kind saw last.")

(defmethod space:start-expert (space expert (kind (eql :s1-board-probe)))
  (setf *probed-board*
        (trivial-garbage:make-weak-pointer (space:space-board space)))
  expert)

(defclass failing-ks (bb:knowledge-source) ())

(defmethod demiurge:ks-watch-keys ((ks failing-ks))
  (error "This knowledge source cannot be registered."))

(defun probed-agent-space (root domain-name)
  "The fixture space with two experts: a board probe, then an agent named
worker whose bundle is DOMAIN-NAME."
  (ensure-fixture-names)
  (let ((name (unique "probed-space")))
    (space:load-space
     (make-space-dir root name
                     (concatenate 'string (header name) (members) (sections) (tools)
                                  (expert-entry "probe" "s1-board-probe")
                                  (expert-entry "worker" "agent"
                                                (format nil "bundle = ~s" domain-name)
                                                "roles = [\"agent\"]")
                                  (policy-key))
                     "rules/space.policy" *operator-policy*))))

(defun in-another-thread (function)
  "The value of FUNCTION called in a thread of its own, so that this thread's
stack holds nothing FUNCTION touched."
  (bordeaux-threads-2:join-thread (bordeaux-threads-2:make-thread function)))

(defun probed-board-collected-p ()
  (trivial-garbage:gc :full t)
  (null (trivial-garbage:weak-pointer-value *probed-board*)))

(deftest a-start-that-fails-midway-leaves-nothing-behind
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain"))
           (domain (demiurge:make-expert-domain
                    :name domain-name
                    :catalogue (demiurge:make-cl-dev-catalogue)
                    :ks-set (list (recording-agent-ks 'recorder record)
                                  (make-instance 'failing-ks :name 'failing)))))
      (with-registered-domain (domain)
        (let ((s (probed-agent-space root domain-name)))
          (ok (eq :failed
                  (in-another-thread
                   (lambda ()
                     (handler-case (progn (space:open-space s) :opened)
                       (error () :failed))))))
          (ok (not (space:space-open-p s)))
          (ok (probed-board-collected-p)
              "the board of the failed open is not kept alive"))))))

;;; A knowledge source that wraps an agent knowledge source under a name of
;;; its own (the versioned wrapper of demiurge/improve).

(deftest a-wrapped-knowledge-source-gets-the-tools-of-its-expert
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain"))
           (domain (demiurge:make-expert-domain
                    :name domain-name
                    :catalogue (demiurge:make-cl-dev-catalogue)
                    :ks-set (list (demiurge/improve:make-versioned-ks
                                   :name 'wrapper
                                   :current (recording-agent-ks 'recorder record)
                                   :split-ratio 1)))))
      (with-registered-domain (domain)
        (let ((s (agent-space root domain-name)))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal '(("lisp-dev/lookup-symbol")) (car record))
              "what the gate permits the expert worker, not nothing")
          (ok (equal "done" (space:space-read s "owner" :result)))
          (ok (equal "worker" (space:section-author s :result)))
          (space:close-space s))))))

;;; Tool grants

(deftest a-tool-grant-matches-whatever-the-case
  (ok (demiurge:tool-grant-matches-p "lisp-dev/lookup-symbol" "lisp-dev/lookup-symbol"))
  (ok (demiurge:tool-grant-matches-p "lisp-dev/lookup-symbol" "Lisp-Dev/Lookup-Symbol"))
  (ok (demiurge:tool-grant-matches-p "Lisp-Dev/Lookup-Symbol" "lisp-dev/lookup-symbol"))
  (ok (demiurge:tool-grant-matches-p "lisp-dev" "Lisp-Dev/Lookup-Symbol") "by capability")
  (ok (demiurge:tool-grant-matches-p "LOOKUP-SYMBOL" "Lisp-Dev/lookup-symbol") "by operation")
  (ok (demiurge:tool-grant-matches-p :lookup-symbol "lisp-dev/Lookup-Symbol"))
  (ok (not (demiurge:tool-grant-matches-p "lookup" "lisp-dev/lookup-symbol")))
  (ok (not (demiurge:tool-grant-matches-p "run-tests" "Lisp-Dev/Lookup-Symbol"))))

(deftest an-empty-tool-grants-key-means-no-tools
  (with-space-root (root)
    (testing "tool-grants = []: the knowledge source is offered nothing"
      (multiple-value-bind (offered result)
          (tools-offered-to root (expert-toml (unique "grants-empty")
                                              "tool-grants = []"))
        (ok (equal "done" result))
        (ok (null offered))))
    (testing "no key: the catalogue of the expert, as before"
      (ok (equal '("lisp-dev/lookup-symbol" "lisp-dev/run-tests" "lisp-dev/search-corpus")
                 (tools-offered-to root (expert-toml (unique "grants-absent"))))))))
