(in-package #:demiurge/workflows)

(defun %status-keyword (status)
  (case status
    ((:working :running) :working)
    ((:completed :done) :completed)
    ((:failed :error) :failed)
    ((:waiting :input-required :input_required) :input-required)
    ((:canceled :cancelled) :canceled)
    (t (if (keywordp status) status :working))))

(defun workflow-a2a-state (status)
  "An A2A task in the state a workflow/task STATUS maps to."
  (let ((status (%status-keyword status)))
    (a2a:make-a2a-task
     :state (or (blackboard-wire/a2a:ksar-status-to-a2a status) status))))

(defun workflow-state-delta (board key value)
  "AG-UI STATE_DELTA for a board section write."
  (declare (ignore board))
  (ag-ui:make-state-delta-event
   :delta (list (blackboard-wire/ag-ui:make-section-patch key value))))

(defun sync-workflow-wire (workflow &key board status summary)
  "Push task-tree progress to A2A + AG-UI when serve/wire systems are loaded."
  (let* ((board (or board (and (project-workflow-p workflow)
                               (project-workflow-board workflow))))
         (a2a (workflow-a2a-state status))
         (delta (and board (workflow-state-delta board :round-summary summary))))
    (list :a2a a2a :delta delta)))

(defun report-workflow-progress (workflow &key board round summary status)
  "Append a per-round summary on BOARD and sync wire adapters when loaded."
  (let* ((board (or board
                    (and (project-workflow-p workflow)
                         (project-workflow-board workflow))))
         (status (or status :working))
         (entry (list :round round
                      :summary summary
                      :status status)))
    (when board
      (when summary
        (bb:write-section board :round-summary summary))
      (let ((prev (bb:read-section board :workflow-progress :default nil)))
        (bb:write-section board :workflow-progress
                          (append (if (listp prev) prev nil)
                                  (list entry)))))
    (let ((wire (sync-workflow-wire workflow
                                    :board board
                                    :status status
                                    :summary summary)))
      (append entry wire))))
