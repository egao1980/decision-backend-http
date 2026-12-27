(in-package #:decision-backend-http)

;;; OpenAI Decisions API: POST /v1/decisions. Questions and answers are arrays
;;; in the same order; one question can be refused.

(defparameter +default-openai-base-url+ "https://api.openai.com")
(defparameter +default-openai-model+ "gpt-6-luna")

(defclass openai-decision-backend (http-decision-backend) ()
  (:documentation "OpenAI Decisions API over the shared HTTP client."))

(defun make-openai-decision-backend (&key base-url api-key
                                       (default-model +default-openai-model+)
                                       secret-ref secret-store request-fn
                                       (timeout 60)
                                       (capabilities '(:batch :images)))
  "Bearer from API-KEY, SECRET-REF, or OPENAI_API_KEY (api.openai.com only)."
  (let ((base-url (or base-url +default-openai-base-url+)))
    (make-instance 'openai-decision-backend
                   :base-url base-url
                   :api-key (or api-key
                                (%vendor-key "OPENAI_API_KEY" base-url
                                             '("api.openai.com")))
                   :default-model default-model
                   :secret-ref secret-ref
                   :secret-store secret-store
                   :request-fn request-fn
                   :timeout timeout
                   :capabilities capabilities)))

(defmethod dec:backend-limit ((backend openai-decision-backend) model limit)
  (declare (ignore model))
  (case limit
    (:questions 400)
    (:options 255)
    (:levels 10)))

(defun %text-part (text)
  (%ht "type" "input_text" "text" text))

(defun %image-part (image)
  (%ht "type" "input_image"
       "image_url"
       (or (dec:decision-image-url image)
           (format nil "data:image/~(~a~);base64,~a"
                   (dec:decision-image-format image)
                   (enc:encode (dec:decision-image-octets image)
                               :encoding :base64)))))

(defun %media-label (media number)
  (format nil "~(~a~) ~d" (dec:decision-media-kind media) number))

(defun %split-media (content)
  "→ (values data media): CONTENT with \"image 1\", \"audio 2\" and so on in
   place of the media, which are numbered in order."
  (let* ((found nil)
         (data (dec:map-content-media
                (lambda (media)
                  (push media found)
                  (%media-label media (length found)))
                content)))
    (values data (reverse found))))

(defun %openai-parts (content)
  "CONTENT as a vector of parts. JSON cannot hold an image, so it says
   \"image N\" there and the labelled image follows."
  (multiple-value-bind (data images) (%split-media content)
    (concatenate 'vector
                 (list (if (stringp data)
                           (%text-part data)
                           (%ht "type" "input_json" "data" data)))
                 (loop for image in images
                       for n from 1
                       collect (%text-part (format nil "image ~d:" n))
                       collect (%image-part image)))))

(defun %openai-input (state)
  (if (typep state '(or null string))
      (or state "")
      (vector (%ht "type" "message" "role" "user"
                   "content" (%openai-parts state)))))

(defun %description-text (description question)
  (when (dec:content-media-kinds description)
    (error 'dec:decision-unsupported
           :capability :images
           :question question
           :message "this service takes text here, not an image or another file"))
  (typecase description
    (null nil)
    (string description)
    ((or cons hash-table) (json:encode description))
    (t (princ-to-string description))))

(defun %criteria-text (question)
  "What yes and no mean, or NIL. A predicate has no field for it."
  (let ((texts (and (dec:binary-question-p question)
                    (%binary-descriptions question))))
    (when texts
      (format nil "~{~a~^; ~}"
              (loop for (key . description) in texts
                    collect (format nil "~a: ~a" key
                                    (%description-text description question)))))))

(defun %openai-instructions (question)
  (let* ((instructions (dec:question-instructions question))
         (criteria (%criteria-text question))
         (parts (cond ((stringp instructions) nil)
                      ((%instruction-parts-p instructions)
                       (mapcar (lambda (part)
                                 (if (stringp part) (%text-part part) (%image-part part)))
                               instructions))
                      (t (coerce (%openai-parts instructions) 'list)))))
    (cond (parts
           (coerce (append parts (and criteria (list (%text-part criteria)))) 'vector))
          (criteria (format nil "~a~%~a" instructions criteria))
          (t instructions))))

(defun %openai-question (question)
  (let ((name (%wire-id (dec:question-id question)))
        (instructions (%openai-instructions question)))
    (etypecase question
      (dec:binary-question
       (%ht "type" "predicate" "name" name "instructions" instructions))
      (dec:choice-question
       (%ht "type" "choice" "name" name "instructions" instructions
            "choices" (map 'vector
                           (lambda (pair)
                             (%ht "value" (%wire-option-key (car pair))
                                  "description" (%description-text (cdr pair) question)))
                           (dec:question-criteria question))))
      (dec:ordinal-question
       (%ht "type" "score" "name" name "instructions" instructions
            "levels" (map 'vector (lambda (level) (%ht "label" level))
                          (dec:question-criteria question)))))))

(defun encode-openai-request (request &key model)
  "Map a DECISION-REQUEST to a /v1/decisions body."
  (let ((request (dec:coerce-decision-request request)))
    (%ht "model" model
         "input" (%openai-input (dec:decision-request-state request))
         "questions" (map 'vector #'%openai-question
                          (dec:decision-request-questions request)))))

(defun %value-probabilities (payload)
  "The array of {value, probability} as an alist."
  (mapcar (lambda (cell) (cons (%jget cell "value") (%jget cell "probability")))
          (%as-list (%jget payload "probabilities"))))

(defun %decode-openai-answer (question payload)
  (let ((type (%jget payload "type")))
    (cond
      ((equal type "refusal")
       (dec:make-refused-answer :question question))
      ((equal type "predicate")
       (%mass-answer question (%noul-mass question (%jget payload "probability"))))
      ((equal type "choice")
       (%mass-answer question (%choice-mass question (%value-probabilities payload))))
      ((equal type "score")
       (%mass-answer question (%score-mass question (%value-probabilities payload))
                     :score (%jget payload "score")))
      (t
       (error 'dec:decision-schema-error
              :question question
              :message (format nil "unknown answer type: ~s" type))))))

(defun decode-openai-response (request payload &key fallback-model)
  "Map a /v1/decisions reply onto REQUEST. Answers are in question order."
  (let* ((request (dec:coerce-decision-request request))
         (questions (dec:decision-request-questions request))
         (answers (%as-list (%jget payload "answers"))))
    (unless (= (length questions) (length answers))
      (error 'dec:decision-schema-error
             :request request
             :message (format nil "~d questions but ~d answers"
                              (length questions) (length answers))))
    (dec:make-decision-result
     :model (or (%jget payload "model") fallback-model)
     :answers (mapcar #'%decode-openai-answer questions answers)
     :usage (decode-systemone-usage payload))))

(defmethod dec:decide ((backend openai-decision-backend) request)
  (let* ((request (dec:coerce-decision-request request))
         (model (dec:resolve-model backend (dec:decision-request-model request))))
    (decode-openai-response request
                            (%post backend "/v1/decisions"
                                   (encode-openai-request request :model model))
                            :fallback-model model)))
