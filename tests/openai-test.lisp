(in-package #:decision-backend-http/tests)

;;; Bodies follow the field names of the published API reference:
;;; https://developers.openai.com/api/reference/resources/decisions/methods/create

(defparameter *openai-reply*
  "{\"model\":\"gpt-6-luna\",
    \"answers\":[
      {\"type\":\"predicate\",\"name\":\"damaged\",\"probability\":0.95},
      {\"type\":\"choice\",\"name\":\"route\",\"choice\":\"refund\",\"confidence\":0.5,
       \"probabilities\":[{\"value\":\"refund\",\"probability\":0.75},
                        {\"value\":\"replace\",\"probability\":0.25}]},
      {\"type\":\"score\",\"name\":\"severity\",\"score\":1.1,\"confidence\":0.4,
       \"probabilities\":[{\"value\":0,\"label\":\"low\",\"probability\":0.1},
                        {\"value\":1,\"label\":\"mid\",\"probability\":0.7},
                        {\"value\":2,\"label\":\"high\",\"probability\":0.2}]},
      {\"type\":\"refusal\",\"name\":\"who\"}],
    \"usage\":{\"input_tokens\":1200,\"input_tokens_details\":{\"cached_tokens\":1024},
             \"output_tokens\":0,\"total_tokens\":1200}}")

(defparameter *openai-questions*
  '((:type :noul :id :damaged :instructions "Is the item damaged?"
     :criteria (:true "visible damage" :false "looks new"))
    (:type :choice :id :route :instructions "Next step?"
     :criteria (:refund "send money back" :replace "send a new one"))
    (:type :score :id :severity :criteria ("low" "mid" "high"))
    (:type :noul :id :who :instructions "Who is this?")))

(defun %openai (request-fn)
  (decision-backend-http:make-openai-decision-backend
   :api-key "k" :request-fn request-fn))

(deftest openai-answers
  (let* ((box (list nil))
         (result (decision-protocol:decide
                  (%openai (%capture-fn box *openai-reply*))
                  (list :state "ticket" :questions *openai-questions*)))
         (answers (decision-protocol:decision-result-answers result))
         (usage (decision-protocol:decision-result-usage result)))
    (flet ((p (answer key)
             (cdr (assoc key (decision-protocol:distribution-mass
                              (decision-protocol:decision-answer-distribution answer))
                         :test #'equal))))
      (ok (equal "https://api.openai.com/v1/decisions" (second (car box))))
      (ok (equal "gpt-6-luna" (decision-protocol:decision-result-model result)))
      (ok (< (abs (- 0.95 (p (first answers) :true))) 1e-6))
      (ok (= 0.75 (p (second answers) :refund)))
      (ok (< (abs (- 0.7 (p (third answers) "mid"))) 1e-6))
      (ok (< (abs (- 1.1 (decision-protocol:decision-answer-score (third answers)))) 1e-6))
      (ok (decision-protocol:refused-answer-p (fourth answers)))
      (ok (= 1024 (decision-protocol:decision-usage-cached-input-tokens usage))))))

(deftest openai-request-shape
  (let ((box (list nil)))
    (decision-protocol:decide (%openai (%capture-fn box *openai-reply*))
                              (list :state "ticket" :questions *openai-questions*))
    (let* ((sent (stack-json:decode (fourth (car box))))
           (questions (coerce (gethash "questions" sent) 'list)))
      (ok (equal "ticket" (gethash "input" sent)))
      (ok (equal '("predicate" "choice" "score" "predicate")
                 (mapcar (lambda (q) (gethash "type" q)) questions)))
      (testing "predicates have no criteria field, so the texts go in the instructions"
        (ok (search "visible damage" (gethash "instructions" (first questions)))))
      (ok (equal "refund" (gethash "value" (elt (gethash "choices" (second questions)) 0))))
      (ok (equal "high" (gethash "label" (elt (gethash "levels" (third questions)) 2)))))))

(deftest openai-images
  (let ((box (list nil))
        (reply "{\"model\":\"gpt-6-luna\",\"answers\":[{\"type\":\"predicate\",\"probability\":0.5}]}"))
    (decision-protocol:decide
     (%openai (%capture-fn box reply))
     (list :state (list (cons "note" "left door") (cons "photo" (%png)))
           :questions (list (list :type :noul :id :q
                                  :instructions
                                  (list "Same as"
                                        (decision-protocol:make-decision-image
                                         :url "https://example.test/a.png"))))))
    (let* ((sent (stack-json:decode (fourth (car box))))
           (content (coerce (gethash "content" (elt (gethash "input" sent) 0)) 'list))
           (instructions (gethash "instructions" (elt (gethash "questions" sent) 0))))
      (ok (equal '("input_json" "input_text" "input_image")
                 (mapcar (lambda (part) (gethash "type" part)) content)))
      (ok (equal "image 1" (gethash "photo" (gethash "data" (first content)))))
      (ok (equal "data:image/png;base64,AQID" (gethash "image_url" (third content))))
      (ok (equal "https://example.test/a.png"
                 (gethash "image_url" (elt instructions 1)))))))

(deftest openai-refuses-what-it-cannot-take
  (testing "question limit"
    (ok (signals (decision-protocol:decide
                  (%openai (%reply 200 *openai-reply*))
                  (list :state "s" :questions (loop for i below 401
                                                    collect (list :type :noul :id i))))
                 'decision-protocol:decision-schema-error)))
  (testing "box question"
    (ok (signals (decision-protocol:decide
                  (%openai (%reply 200 "{}"))
                  '(:state "s" :questions ((:type :box :id :q))))
                 'decision-protocol:decision-unsupported)))
  (testing "image as a description"
    (dolist (question (list (list :type :choice :id :q :criteria (list :a (%png) :b "b"))
                            (list :type :noul :id :q :criteria (list :true (%png)))))
      (ok (signals (decision-protocol:decide
                    (%openai (%reply 200 "{}"))
                    (list :state "s" :questions (list question)))
                   'decision-protocol:decision-unsupported)))))

(deftest openai-missing-answer
  (ok (signals (decision-protocol:decide
                (%openai (%reply 200 "{\"model\":\"m\",\"answers\":[]}"))
                '(:state "s" :questions ((:type :noul :id :q))))
               'decision-protocol:decision-schema-error)))

(defun %call-with-env (name value thunk)
  (let ((old (uiop:getenv name)))
    (setf (uiop:getenv name) value)
    (unwind-protect (funcall thunk)
      (setf (uiop:getenv name) (or old "")))))

(deftest-parametrize environment-keys-go-to-their-vendor-only
    ((constructor variable url sent)
     :ids ("jev" "jev-us" "jev-path" "jev-elsewhere" "jev-http" "jev-lookalike"
           "jev-userinfo" "sidecar" "generic-to-jev" "openai" "openai-elsewhere")
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY" nil t)
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY"
      "https://api.us.typesafe.ai" t)
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY"
      "https://api.typesafe.ai/" t)
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY"
      "https://proxy.example" nil)
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY"
      "http://api.typesafe.ai" nil)
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY"
      "https://api.typesafe.ai.example" nil)
     ('decision-backend-http:make-jev-decision-backend "TYPESAFE_API_KEY"
      "https://api.typesafe.ai:x@proxy.example" nil)
     ('decision-backend-http:make-http-decision-backend "TYPESAFE_API_KEY"
      "http://127.0.0.1:8009" nil)
     ('decision-backend-http:make-http-decision-backend "TYPESAFE_API_KEY"
      "https://api.typesafe.ai" t)
     ('decision-backend-http:make-openai-decision-backend "OPENAI_API_KEY" nil t)
     ('decision-backend-http:make-openai-decision-backend "OPENAI_API_KEY"
      "https://proxy.example" nil))
  (let ((key (%call-with-env variable "env-key"
                             (lambda ()
                               (decision-backend-http:http-decision-api-key
                                (funcall constructor :base-url url))))))
    (ok (eq sent (equal key "env-key")))))
