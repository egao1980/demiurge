(in-package #:demiurge/collab)

;;; docs/SPACE-S10.md. An expert bids by deriving a section: one entry for each
;;; task it offers to do. The entries become its bids in the store. Members bid
;;; with the tool.

(define-condition collab-bids-error (space:space-error)
  ((section :initarg :section :reader collab-bids-error-section)
   (entry :initarg :entry :initform nil :reader collab-bids-error-entry)
   (message :initarg :message :reader collab-bids-error-message))
  (:report (lambda (condition stream)
             (format stream "The bids in the section ~a cannot be used: ~a~@[ The entry: ~s~]"
                     (collab-bids-error-section condition) (collab-bids-error-message condition)
                     (collab-bids-error-entry condition))))
  (:documentation "A section of bids that no expert derives, or an entry that is no bid."))

(defun %bid-entry (space section entry)
  "ENTRY as the task and the arguments of PLACE-BID. What a rule had no value for,
:NONE, is left out."
  (or (ignore-errors
       (destructuring-bind (&key task host offers fit cost within) entry
         (check-type task (integer 1))
         (cons task (loop for (key value) on (list :host host :offers offers :fit fit
                                                   :cost cost :within within)
                            by #'cddr
                          unless (member value '(nil :none))
                            append (list key value)))))
      (error 'collab-bids-error :space space :section section :entry entry
                                :message "it is not (:task id) with any of :host :offers :fit :cost :within.")))

(defun %same-bid-p (bid arguments)
  (destructuring-bind (&key host (offers (collab:bid-offers bid)) fit cost within) arguments
    (and (equal host (collab:bid-host bid))
         (equal offers (collab:bid-offers bid))
         (eql fit (collab:bid-fit bid))
         (eql cost (collab:bid-cost bid))
         (eql (and within (+ (collab:bid-time bid) within)) (collab:bid-ready-at bid)))))

(defun %bring-bid (store bidder task arguments offered-p)
  "Make the bid of BIDDER for TASK what its section says. True when that changed it."
  (let ((id (collab:task-id task))
        (bid (find bidder (collab:task-bids task) :key #'collab:bid-lane :test #'equal)))
    (handler-case
        (cond ((not offered-p) (and bid (collab:withdraw-bid store id bidder)))
              ((not (and bid (%same-bid-p bid arguments)))
               (apply #'collab:place-bid store id bidder arguments)))
      ;; awarded or deleted since the task was read
      ((or collab:task-takes-no-bids collab:task-not-found) () nil))))

(defun %bring-bids (mount section)
  "Make the bids of the expert that derives SECTION what SECTION says. One bad
entry does not keep the others back; its error comes at the end."
  (let* ((space (collab-mount-space mount))
         (store (collab-mount-store mount))
         (bidder (space:section-derived-by space section))
         (offered '())
         (problem nil)
         (changed nil))
    (space:require-space-permission space bidder :call "collab/task-bid")
    (flet ((refused (condition)
             (unless problem (setf problem condition))))
      (dolist (entry (bb:read-section (space:space-board space) section))
        (handler-case (push (%bid-entry space section entry) offered)
          (collab-bids-error (condition) (refused condition))))
      (dolist (task (collab:list-tasks store :state :bidding))
        (let ((entry (assoc (collab:task-id task) offered)))
          (handler-case
              (when (%bring-bid store bidder task (rest entry) (and entry t))
                (setf changed t))
            (type-error (condition)
              (refused (make-condition 'collab-bids-error
                                       :space space :section section :entry entry
                                       :message (princ-to-string condition))))))))
    (when changed
      (refresh-collab-sections mount))
    (when problem
      (error problem))))

(defun %watch-bids (mount section)
  "Bring the bids now, and each time SECTION is written or removed."
  (let* ((space (collab-mount-space mount))
         (board (space:space-board space))
         (name (format nil "collab-bids/~(~a~)" section)))
    (unless (space:section-derived-by space section)
      (error 'collab-bids-error :space space :section section :message "no expert derives it."))
    (flet ((bring (board ksar)
             (declare (ignore board ksar))
             (%bring-bids mount section)))
      (flet ((enqueue ()
               (bb:enqueue-ksar board (bb:make-ksar :watcher-id name :blackboard board
                                                    :triggered-key section :handler #'bring))))
        (bb:watch board :id name :requires (list section) :handler #'bring)
        ;; a watcher fires for writes only. This runs with the lock of the board
        ;; held and before the change is there: it only puts the work on the agenda
        (bb:add-section-write-interceptor
         board name
         (lambda (written changes)
           (when (and (eq written board)
                      (find-if (lambda (change)
                                 (and (eq :remove (bb:section-change-kind change))
                                      (eq section (bb:section-change-key change))))
                               changes))
             (enqueue))))
        ;; the space may have been closed between the section and the bids
        (enqueue)))))
