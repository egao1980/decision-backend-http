(in-package #:decision-backend-http)

;;; Gemini Decisions API: POST /v1beta/decisions. Questions and answers are
;;; System One maps; the state is an input of text and media blocks.

(defparameter +default-gemini-base-url+ "https://generativelanguage.googleapis.com")
(defparameter +default-gemini-model+ "gemini-decision-2")

(defclass gemini-decision-backend (http-decision-backend) ()
  (:documentation "Gemini Decisions API over the shared HTTP client."))

(defun make-gemini-decision-backend (&key base-url api-key
                                       (default-model +default-gemini-model+)
                                       secret-ref secret-store request-fn
                                       (timeout 60)
                                       (capabilities '(:batch :images)))
  "Key from API-KEY, SECRET-REF, or GEMINI_API_KEY (Google's own host only)."
  (let ((base-url (or base-url +default-gemini-base-url+)))
    (make-instance 'gemini-decision-backend
                   :base-url base-url
                   :api-key (or api-key
                                (%vendor-key "GEMINI_API_KEY" base-url
                                             '("generativelanguage.googleapis.com")))
                   :default-model default-model
                   :secret-ref secret-ref
                   :secret-store secret-store
                   :request-fn request-fn
                   :timeout timeout
                   :capabilities capabilities)))

(defmethod dec:backend-limit ((backend gemini-decision-backend) model limit)
  (declare (ignore model))
  (case limit
    (:questions 1000)
    ((:options :levels) 255)
    (:context-tokens 262144)))

(defmethod key-header ((backend gemini-decision-backend) key)
  (cons "x-goog-api-key" key))

(defun %gemini-text (text)
  (%ht "type" "text" "text" text))

(defun %gemini-image (image)
  (let ((octets (dec:decision-image-octets image)))
    (if octets
        (%ht "type" "image"
             "mime_type" (format nil "image/~(~a~)" (dec:decision-image-format image))
             "data" (enc:encode octets :encoding :base64))
        (%ht "type" "image" "uri" (dec:decision-image-url image)))))

(defun %gemini-input (state)
  "A string as it is. Other content is JSON text, then its labelled images."
  (if (typep state '(or null string))
      (or state "")
      (multiple-value-bind (data images) (%split-images state)
        (concatenate 'vector
                     (list (%gemini-text (if (stringp data) data (json:encode data))))
                     ;; Adjacent texts are joined without a separator.
                     (loop for image in images
                           for n from 1
                           collect (%gemini-text (format nil "~%image ~d:~%" n))
                           collect (%gemini-image image))))))

(defun %gemini-question (question)
  (let ((instructions (%description-text (dec:question-instructions question) question)))
    (flet ((object (type criteria)
             (%ht "type" type "instructions" (or instructions "") "criteria" criteria))
           (table (pairs suffix)
             (let ((h (make-hash-table :test 'equal)))
               (loop for (key . description) in pairs
                     do (setf (gethash (concatenate 'string (%wire-option-key key) suffix) h)
                              (or (%description-text description question) "")))
               h)))
      (etypecase question
        (dec:binary-question
         (let ((pairs (%binary-descriptions question)))
           (object "noul" (if pairs (table pairs "_description") :omit))))
        (dec:choice-question
         (object "choice" (table (dec:question-criteria question) "")))
        (dec:ordinal-question
         (object "score" (coerce (dec:question-criteria question) 'vector)))))))

(defun encode-gemini-request (request &key model)
  "Map a DECISION-REQUEST to a /v1beta/decisions body."
  (let ((request (dec:coerce-decision-request request))
        (questions (make-hash-table :test 'equal)))
    (dolist (question (dec:decision-request-questions request))
      (setf (gethash (%wire-id (dec:question-id question)) questions)
            (%gemini-question question)))
    (%ht "model" model
         "input" (%gemini-input (dec:decision-request-state request))
         "questions" questions)))

(defun decode-gemini-response (request payload &key fallback-model)
  "Map a /v1beta/decisions reply onto REQUEST. Its answers are System One's."
  (let ((tokens (%jget (%jget payload "usage") "total_input_tokens")))
    (dec:make-decision-result
     :model (or (%jget payload "model") fallback-model)
     :answers (decode-systemone-answers (dec:coerce-decision-request request) payload)
     :usage (dec:make-decision-usage
             :input-tokens (if (integerp tokens) tokens 0)))))

(defmethod dec:decide ((backend gemini-decision-backend) request)
  (let* ((request (dec:coerce-decision-request request))
         (model (dec:resolve-model backend (dec:decision-request-model request))))
    (decode-gemini-response request
                            (%post backend "/v1beta/decisions"
                                   (encode-gemini-request request :model model))
                            :fallback-model model)))
