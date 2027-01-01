(defpackage #:demiurge/llama-cpp
  (:use #:cl)
  (:import-from #:demiurge #:register-extension)
  (:documentation
   "The kind llama-cpp of [[llm.catalog]]: a model file run in this process."))

(in-package #:demiurge/llama-cpp)

(defun make-backend (entry)
  "The backend of a catalog ENTRY: its model-path or model, or LLAMA_MODEL_PATH."
  (flet ((given (key)
           (let ((value (getf entry key)))
             (and value (plusp (length (string value))) value))))
    (llm-backend-llama-cpp:make-llama-cpp-backend
     :model-path (or (given :model-path)
                     (given :model)
                     (uiop:getenv "LLAMA_MODEL_PATH")))))

(register-extension :llm-backend :llama-cpp 'make-backend)
