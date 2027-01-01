(in-package #:demiurge/serve)

(defun render-expert-transcript (domain board &key stream)
  "Print DOMAIN's board sections."
  (let ((out (or stream *standard-output*)))
    (format out "~&[demiurge] ~a~%" (expert-name domain))
    (dolist (key (bb:list-sections board))
      (format out "  ~a: ~a~%" key (bb:read-section board key :default nil)))
    board))
