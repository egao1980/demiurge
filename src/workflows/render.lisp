(defpackage #:demiurge/render
  (:use #:cl)
  (:import-from #:demiurge #:register-extension)
  (:documentation
   "Research documents through doc-extract-render: markdown, and PDF by a browser."))

(in-package #:demiurge/render)

(defun render-markdown (document &key stream profile)
  (doc-extract-render:render-document document :markdown
                                      :stream stream :profile profile))

(defun render-pdf (document &key stream profile)
  (doc-extract-render:render-document document :pdf
                                      :stream stream :profile profile))

(register-extension :document-renderer :markdown 'render-markdown)
(register-extension :document-renderer :pdf 'render-pdf)
