(in-package #:decision-backend-http)

;;; One HTTP client, two endpoints: local Kev sidecar and hosted Jev.
;;; POST {base}/v1/systemone. Optional /permute and /separate.
;;; Bearer material is resolved at the call boundary; never journaled.
;;; Wire confidence is discarded — policies consume full mass.

(defparameter +default-systemone-base-url+ "http://127.0.0.1:8009")
(defparameter +default-systemone-model+ "kev-4b")
(defparameter +default-jev-base-url+ "https://api.typesafe.ai")

(defclass http-decision-backend (dec:decision-backend)
  ((base-url :initarg :base-url :accessor http-decision-base-url
             :initform +default-systemone-base-url+)
   (api-key :initarg :api-key :accessor http-decision-api-key :initform nil)
   (default-model :initarg :default-model :accessor http-decision-default-model
                  :initform +default-systemone-model+)
   (secret-ref :initarg :secret-ref :accessor http-decision-secret-ref
               :initform nil)
   (secret-store :initarg :secret-store :accessor http-decision-secret-store
                 :initform nil)
   (request-fn :initarg :request-fn :accessor http-decision-request-fn
               :initform nil)
   (timeout :initarg :timeout :accessor http-decision-timeout :initform 60)
   (capabilities :initarg :capabilities :accessor http-decision-capabilities
                 :initform '(:batch :permute :separate))))

(defun http-decision-backend-p (object)
  (typep object 'http-decision-backend))

(defun %env (name)
  (let ((v (uiop:getenv name)))
    (and v (plusp (length v)) v)))

(defun %vendor-key (name base-url hosts)
  "The API key in env NAME, but only for https on one of the vendor's HOSTS."
  (when (some (lambda (host)
                (let* ((prefix (format nil "https://~a" host))
                       (end (mismatch prefix base-url :test #'char-equal)))
                  ;; Only a path may follow: not a port or user@other-host.
                  (or (null end)
                      (and (= end (length prefix))
                           (char= #\/ (char base-url end))))))
              hosts)
    (%env name)))

(defparameter +jev-hosts+ '("api.typesafe.ai" "api.us.typesafe.ai"))

(defun make-http-decision-backend (&key base-url api-key default-model
                                     secret-ref secret-store request-fn
                                     (timeout 60)
                                     (capabilities '(:batch :permute :separate)))
  "A /v1/systemone server. Without API-KEY, KEV_API_KEY is sent;
   TYPESAFE_API_KEY goes to TypeSafe's own hosts only."
  (let ((base-url (or base-url
                      (%env "DECISION_BASE_URL")
                      (%env "KEV_BASE_URL")
                      +default-systemone-base-url+)))
    (make-instance 'http-decision-backend
                   :base-url base-url
                   :api-key (or api-key
                                (%vendor-key "TYPESAFE_API_KEY" base-url +jev-hosts+)
                                (%env "KEV_API_KEY"))
                   :default-model (or default-model
                                      (%env "DECISION_MODEL")
                                      +default-systemone-model+)
                   :secret-ref secret-ref
                   :secret-store secret-store
                   :request-fn request-fn
                   :timeout timeout
                   :capabilities capabilities)))

(defun use-http-decision-backend (&rest args &key &allow-other-keys)
  (setf dec:*decision-backend* (apply #'make-http-decision-backend args)))

(defclass jev-decision-backend (http-decision-backend) ()
  (:documentation "Hosted Jev: System One with the published request limits."))

(defmethod dec:backend-limit ((backend jev-decision-backend) model limit)
  (declare (ignore model))
  (case limit
    (:options 255)
    (:levels 10)
    (:context-tokens 64000)))

(defun make-jev-decision-backend (&key base-url api-key (default-model "jev-latest")
                                    secret-ref secret-store request-fn
                                    (timeout 60)
                                    (capabilities '(:batch :box :images)))
  "Same HTTP client, hosted Jev defaults and limits. Pin DEFAULT-MODEL to a
   versioned id before you tune thresholds; box questions need Jev 1.14.
   Bearer from API-KEY, SECRET-REF, or TYPESAFE_API_KEY (TypeSafe's own hosts
   only), never inline in the body."
  (let ((base-url (or base-url (%env "JEV_BASE_URL") +default-jev-base-url+)))
    (make-instance 'jev-decision-backend
                   :base-url base-url
                   :api-key (or api-key
                                (%vendor-key "TYPESAFE_API_KEY" base-url +jev-hosts+))
                   :default-model default-model
                   :secret-ref secret-ref
                   :secret-store secret-store
                   :request-fn request-fn
                   :timeout timeout
                   :capabilities capabilities)))

(defun %model-key (model)
  (cond
    ((null model) "")
    ((stringp model) (string-downcase model))
    ((symbolp model) (string-downcase (symbol-name model)))
    (t (string-downcase (princ-to-string model)))))

(defmethod dec:resolve-model ((backend http-decision-backend) model)
  (let ((key (%model-key (or model (http-decision-default-model backend)))))
    (cond
      ((or (string= key "")
           (string= key "kev-latest")
           (string= key "kev"))
       "kev-4b")
      ((or (string= key "jev-latest")
           (string= key "jev"))
       "jev-latest")
      ((stringp model) model)
      ((and (null model) (http-decision-default-model backend))
       (http-decision-default-model backend))
      ((symbolp model) (string-downcase (symbol-name model)))
      (t key))))

(defmethod dec:backend-supports-p ((backend http-decision-backend) capability)
  (and (member capability (http-decision-capabilities backend)) t))

(defun %join (base path)
  (format nil "~a~a" (string-right-trim "/" (or base "")) path))

(defun %ht (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          unless (or (null k) (eq v :omit) (null v))
            do (setf (gethash k h) v))
    h))

(defun %wire-id (id)
  (cond
    ((stringp id) id)
    ((symbolp id) (string-downcase (symbol-name id)))
    (t (princ-to-string id))))

(defun %wire-option-key (key)
  (cond
    ((stringp key) key)
    ((symbolp key) (string-downcase (symbol-name key)))
    (t (princ-to-string key))))

(defun %jget (object key)
  (cond
    ((hash-table-p object)
     (or (gethash key object)
         (and (stringp key) (gethash (intern (string-upcase key) :keyword) object))))
    ((and (consp object) (keywordp (car object)))
     (getf object (if (keywordp key)
                      key
                      (intern (string-upcase key) :keyword))))
    (t nil)))

(defun %as-list (object)
  (cond
    ((null object) nil)
    ((vectorp object) (coerce object 'list))
    ((listp object) object)
    (t (list object))))

(defun %as-alist (object)
  (cond
    ((null object) nil)
    ((hash-table-p object)
     (let ((out nil))
       (maphash (lambda (k v) (push (cons k v) out)) object)
       (nreverse out)))
    ((and (consp object) (consp (car object)))
     object)
    (t nil)))

(defun %image-reference (image assets)
  "The key of IMAGE in ASSETS (key → (image . asset)), added when new. The
   service replaces the key in plain text wherever it occurs, so it has a
   random part of fixed width."
  (unless (dec:decision-image-octets image)
    (error 'dec:decision-unsupported
           :capability :images
           :message "System One takes image octets, not a URL"))
  (or (loop for key being the hash-keys of assets using (hash-value entry)
            when (eq (car entry) image) return key)
      (let ((key (format nil "image-~d-~36,8,'0r"
                         (1+ (hash-table-count assets)) (random (expt 36 8)))))
        (setf (gethash key assets)
              (cons image
                    (%ht "type" "image"
                         "format" (string-downcase
                                   (symbol-name (dec:decision-image-format image)))
                         "data_base64" (enc:encode (dec:decision-image-octets image)
                                                   :encoding :base64))))
        key)))

(defun %content-wire (content assets)
  (dec:map-content-images (lambda (image) (%image-reference image assets))
                          content))

(defun %instruction-parts-p (content)
  (and (consp content)
       (every (lambda (part) (or (stringp part) (dec:decision-image-p part)))
              content)))

(defun %instructions-wire (instructions assets)
  "A list of strings and images becomes one sentence with image references."
  (let ((content (%content-wire instructions assets)))
    (if (%instruction-parts-p instructions)
        (format nil "~{~a~^ ~}" content)
        content)))

(defun %binary-descriptions (question)
  "What yes and no mean, as an alist of wire key → text."
  (let ((criteria (dec:question-criteria question)))
    (loop for option in (dec:question-options question)
          for description = (if (consp (first criteria))
                                (cdr (assoc option criteria))
                                (getf criteria option))
          when description
            collect (cons (%wire-option-key option) description))))

(defun %question-criteria-wire (question assets)
  (flet ((object (pairs)
           (let ((h (make-hash-table :test 'equal)))
             (loop for (key . description) in pairs
                   do (setf (gethash (%wire-option-key key) h)
                            (typecase description
                              (null "")
                              ((or string cons hash-table dec:decision-image)
                               (%content-wire description assets))
                              (t (princ-to-string description)))))
             h)))
    (etypecase question
      (dec:box-question :omit)
      (dec:binary-question
       (let ((pairs (%binary-descriptions question)))
         (if pairs (object pairs) :omit)))
      (dec:choice-question (object (dec:question-criteria question)))
      (dec:ordinal-question (coerce (dec:question-criteria question) 'vector)))))

(defun encode-systemone-request (request &key model extras)
  "Map DECISION-REQUEST to a System One body hash-table.
   Question ids are map keys — they are not placed in question text.
   Images become entries of the top-level assets map."
  (let* ((request (dec:coerce-decision-request request))
         (questions (make-hash-table :test 'equal))
         (images (make-hash-table :test 'equal))
         (body (%ht "model" model
                    "state" (or (%content-wire (dec:decision-request-state request)
                                               images)
                                "")
                    "questions" questions)))
    (dolist (q (dec:decision-request-questions request))
      (setf (gethash (%wire-id (dec:question-id q)) questions)
            (%ht "type" (string-downcase (symbol-name (dec:question-wire-type q)))
                 "instructions" (or (%instructions-wire (dec:question-instructions q)
                                                        images)
                                    "")
                 "criteria" (%question-criteria-wire q images))))
    (when (plusp (hash-table-count images))
      (let ((assets (make-hash-table :test 'equal)))
        (maphash (lambda (key entry) (setf (gethash key assets) (cdr entry))) images)
        (setf (gethash "assets" body) assets)))
    (when (dec:decision-request-allow-none request)
      (setf (gethash "allow_none" body) t))
    (loop for (k v) on extras by #'cddr
          do (setf (gethash (substitute #\_ #\- (%wire-option-key k)) body) v))
    body))

(defun %match-option (wire-key options question)
  (let ((found (member wire-key options
                       :test (lambda (a b)
                               (or (equal a b)
                                   (equal (%wire-option-key a) (%wire-option-key b)))))))
    (if found
        (first found)
        (error 'dec:decision-schema-error
               :question question
               :message (format nil "answer has an unknown option: ~s" wire-key)))))

(defun %probability (value question)
  "VALUE as a probability. A missing one is an error, never 0."
  (if (and (realp value) (<= 0 value 1))
      value
      (error 'dec:decision-schema-error
             :question question
             :message (format nil "not a probability: ~s" value))))

(defun %noul-mass (question p)
  (let ((options (dec:question-options question))
        (p (float (%probability p question) 1d0)))
    (cond
      ((= (length options) 2)
       (list (cons (first options) p)
             (cons (second options) (- 1d0 p))))
      (t
       (list (cons :true p) (cons :false (- 1d0 p)))))))

(defun %choice-mass (question probabilities)
  (let ((options (dec:question-options question)))
    (mapcar (lambda (p)
              (cons (%match-option (car p) options question)
                    (%probability (cdr p) question)))
            (%as-alist probabilities))))

(defun %score-mass (question probabilities)
  (let ((levels (dec:question-criteria question))
        (alist (%as-alist probabilities)))
    (loop for level in levels
          for i from 0
          for cell = (or (assoc (princ-to-string i) alist :test #'equal)
                         (assoc i alist :test #'equal)
                         (assoc level alist :test #'equal)
                         (assoc (%wire-option-key level) alist :test #'equal))
          collect (cons level (%probability (cdr cell) question)))))

(defun %decode-box (question payload)
  (let ((box (%jget payload "box"))
        (confidence (%jget payload "confidence")))
    (dec:make-box-answer
     :question question
     :region (dec:make-box-region :top (%jget box "top") :bottom (%jget box "bottom")
                                  :left (%jget box "left") :right (%jget box "right"))
     :confidence (and (realp confidence) confidence))))

(defun %mass-answer (question mass &key score none-probability)
  (dec:make-decision-answer
   :question question
   :distribution (dec:make-probability-distribution
                  :mass (dec:normalize-mass mass))
   :score (and (realp score) score)
   :none-probability (and (realp none-probability) none-probability)))

(defun decode-systemone-answer (question payload)
  "PAYLOAD is one System One answer object. The confidence of a mass is ignored."
  (let ((type (or (%jget payload "type")
                  (string-downcase (symbol-name (dec:question-wire-type question))))))
    (flet ((answer (mass)
             (%mass-answer question mass
                           :score (%jget payload "score")
                           :none-probability (%jget payload "none_probability"))))
      (cond
        ((member type '("noul" "binary") :test #'equal)
         (answer (%noul-mass question (%jget payload "noul"))))
        ((equal type "choice")
         (answer (%choice-mass question (%jget payload "probabilities"))))
        ((member type '("score" "ordinal") :test #'equal)
         (answer (%score-mass question (%jget payload "probabilities"))))
        ((equal type "box")
         (%decode-box question payload))
        (t
         (error 'dec:decision-schema-error
                :question question
                :message (format nil "unknown answer type: ~s" type)))))))

(defun decode-systemone-answers (request payload)
  "Map a System One answers object onto REQUEST questions, in request order."
  (let ((answers-obj (%jget payload "answers")))
    (mapcar (lambda (q)
              (let ((cell (or (%jget answers-obj (%wire-id (dec:question-id q)))
                              (%jget answers-obj (dec:question-id q)))))
                (unless cell
                  (error 'dec:decision-schema-error
                         :request request
                         :question q
                         :message (format nil "missing answer for question ~s"
                                          (dec:question-id q))))
                (decode-systemone-answer q cell)))
            (dec:decision-request-questions request))))

(defun decode-systemone-usage (payload)
  (let ((usage (%jget payload "usage")))
    (flet ((tokens (object key)
             (let ((n (%jget object key)))
               (if (integerp n) n 0))))
      (dec:make-decision-usage
       :input-tokens (tokens usage "input_tokens")
       :cached-input-tokens (tokens (%jget usage "input_tokens_details")
                                    "cached_tokens")
       :output-tokens (tokens usage "output_tokens")))))

(defun decode-systemone-response (request payload &key fallback-model)
  (dec:make-decision-result
   :model (or (%jget payload "model") fallback-model)
   :answers (decode-systemone-answers request payload)
   :usage (decode-systemone-usage payload)))

(defun %permute-cell (question item)
  (cond
    ((hash-table-p item)
     (or (%jget item (%wire-id (dec:question-id question)))
         (%jget item "answer")
         item))
    (t item)))

(defun decode-permute-answers (question payload)
  "Accept answers as a map, an array of maps, or permutations[]."
  (let ((answers (%jget payload "answers"))
        (perms (%jget payload "permutations")))
    (cond
      ((or (vectorp answers)
           (and (consp answers) (not (hash-table-p answers))))
       (mapcar (lambda (item)
                 (decode-systemone-answer question (%permute-cell question item)))
               (%as-list answers)))
      ((or (vectorp perms) (consp perms))
       (mapcar (lambda (item)
                 (let ((cell (or (%jget item "answers") item)))
                   (decode-systemone-answer question (%permute-cell question cell))))
               (%as-list perms)))
      (answers
       (list (decode-systemone-answer question
                                      (%permute-cell question answers))))
      (t
       (error 'dec:decision-schema-error
              :question question
              :message "permute response has no answers")))))

(defun %bearer (backend)
  (or (http-decision-api-key backend)
      (let ((ref (http-decision-secret-ref backend))
            (store (http-decision-secret-store backend)))
        (when (and ref store)
          (sec:resolve-secret store ref)))))

(defgeneric key-header (backend key)
  (:documentation "The header (name . value) that carries the API KEY.")
  (:method (backend key)
    (declare (ignore backend))
    (cons "authorization" (format nil "Bearer ~a" key))))

(defun %headers (backend &optional extra)
  (let ((h (list* '("content-type" . "application/json")
                  '("accept" . "application/json")
                  extra))
        (token (%bearer backend)))
    (when (and token (plusp (length token)))
      (push (key-header backend token) h))
    h))

(defun %body-string (response)
  (let ((b (http.p:response-body response)))
    (cond
      ((stringp b) b)
      ((and (vectorp b) (not (stringp b)))
       (enc:decode b :encoding :utf-8))
      (t ""))))

(defun %http-request (backend method url &key headers content)
  (unless http.p:*http-backend*
    (error 'dec:decision-unavailable
           :message "*http-backend* is nil — bind an http-protocol backend"))
  (handler-case
      (let ((res (apply #'http:request method url
                        :headers headers
                        :timeout (http-decision-timeout backend)
                        (and content (list :content content)))))
        (values (http.p:response-status res)
                (%body-string res)
                (http.p:response-header res "retry-after")))
    (http.p:http-timeout-error (c)
      (error 'dec:decision-timeout
             :limit (http-decision-timeout backend)
             :message (princ-to-string c)))
    (error (c)
      (error 'dec:decision-unavailable
             :message (format nil "http request failed: ~a" c)))))

(defun %decode-json (body)
  (handler-case (json:decode body)
    (error (c)
      (error 'dec:decision-schema-error
             :message (format nil "invalid JSON: ~a" c)))))

(defun %error-text (body)
  "The message in an error BODY: Jev puts it under detail, others under error.
   A plain-text body is the message itself, cut at 200 characters; HTML is not."
  (let* ((object (handler-case (json:decode body)
                   (error () nil)))
         (found (or (%jget object "detail") (%jget object "error"))))
    (labels ((text (value)
               (cond ((stringp value) value)
                     ((hash-table-p value)
                      (or (%jget value "message") (%jget value "msg")
                          (json:encode value)))
                     ((typep value '(or cons vector))
                      (format nil "~{~a~^; ~}" (map 'list #'text value)))
                     (t (princ-to-string value)))))
      (let ((plain (and (null object) (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                   body))))
        (cond (found (text found))
              ((and plain (plusp (length plain)) (char/= #\< (char plain 0)))
               (subseq plain 0 (min 200 (length plain)))))))))

(defun %raise-http (status body retry-after)
  (let ((message (format nil "HTTP ~a~@[: ~a~]" status (%error-text body)))
        (seconds (and (stringp retry-after)
                      (parse-integer retry-after :junk-allowed t))))
    (case status
      (422 (error 'dec:decision-schema-error :message message))
      (429 (error 'dec:decision-rate-limited :message message :retry-after seconds))
      ((408 504) (error 'dec:decision-timeout :limit nil :message message))
      (t (error (if (<= 400 status 499) 'dec:decision-error 'dec:decision-unavailable)
                :message message)))))

(defun %post (backend path object &optional headers)
  "POST OBJECT as JSON to PATH. → the decoded reply, or a DECISION-ERROR.
   A REQUEST-FN returns (values status body retry-after)."
  (let ((send (or (http-decision-request-fn backend)
                  (lambda (method url &key headers content)
                    (%http-request backend method url :headers headers :content content)))))
    (multiple-value-bind (status body retry-after)
        (funcall send :post (%join (http-decision-base-url backend) path)
                      :headers (%headers backend headers)
                      :content (json:encode object))
      (unless (<= 200 status 299)
        (%raise-http status body retry-after))
      (%decode-json body))))

(defun %image-headers (object)
  "Jev refuses images and box questions without this header."
  (when (or (gethash "assets" object)
            (loop for question being the hash-values of (gethash "questions" object)
                    thereis (equal "box" (gethash "type" question))))
    '(("typesafe-danger-zone-images" . "true"))))

(defun %post-systemone (backend path request)
  (let* ((request (dec:coerce-decision-request request))
         (model (dec:resolve-model backend (dec:decision-request-model request)))
         (object (encode-systemone-request request :model model)))
    ;; Server model is the journaled pin; the alias is only the fallback.
    (decode-systemone-response request
                               (%post backend path object (%image-headers object))
                               :fallback-model model)))

(defmethod dec:decide ((backend http-decision-backend) request)
  (%post-systemone backend "/v1/systemone" request))

(defmethod dec:permute ((backend http-decision-backend) request question-id
                        &key (n-perm 2) seed)
  (unless (dec:backend-supports-p backend :permute)
    (error 'dec:decision-unsupported
           :capability :permute
           :message "http backend is not configured for :permute"))
  (let* ((request (dec:coerce-decision-request request))
         (question (find question-id (dec:decision-request-questions request)
                         :key #'dec:question-id :test #'equal)))
    (unless question
      (error 'dec:decision-schema-error
             :request request
             :message (format nil "no question with id ~s" question-id)))
    (let* ((model (dec:resolve-model backend (dec:decision-request-model request)))
           (object (encode-systemone-request
                    request :model model
                    :extras (list :question-id (%wire-id question-id)
                                  :n-perm n-perm
                                  :seed seed))))
      (decode-permute-answers
       question
       (%post backend "/v1/systemone/permute" object (%image-headers object))))))

(defmethod dec:decide-separate ((backend http-decision-backend) request)
  (unless (dec:backend-supports-p backend :separate)
    (error 'dec:decision-unsupported
           :capability :separate
           :message "http backend is not configured for :separate"))
  (%post-systemone backend "/v1/systemone/separate" request))
