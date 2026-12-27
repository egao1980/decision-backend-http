(in-package #:decision-backend-http/tests)

;;; Field names from https://aistudio.google.com/docs/decisions-api (2026-12-27).

(defparameter *gemini-reply*
  "{\"answers\":{
     \"damaged\":{\"type\":\"noul\",\"noul\":0.75,\"confidence\":0.75},
     \"route\":{\"type\":\"choice\",\"choice\":\"refund\",\"confidence\":0.75,
               \"probabilities\":{\"refund\":0.75,\"replace\":0.25}},
     \"severity\":{\"type\":\"score\",\"score\":1.25,\"confidence\":0.5,
                  \"legend\":{\"0\":\"low\",\"1\":\"mid\",\"2\":\"high\"},
                  \"probabilities\":{\"0\":0,\"1\":0.75,\"2\":0.25}}},
    \"usage\":{\"total_input_tokens\":120,\"total_output_tokens\":0,\"total_tokens\":120}}")

(defparameter *gemini-questions*
  '((:type :noul :id :damaged :instructions "Is the item damaged?"
     :criteria (:false "looks new" :true "visible damage"))
    (:type :choice :id :route :instructions "Next step?"
     :criteria (:refund "send money back" :replace "send a new one"))
    (:type :score :id :severity :instructions "How bad?" :criteria ("low" "mid" "high"))))

(defun %gemini (request-fn)
  (decision-backend-http:make-gemini-decision-backend
   :api-key "g-key" :request-fn request-fn))

(deftest gemini-round-trip
  (let* ((box (list nil))
         (result (decision-protocol:decide
                  (%gemini (%capture-fn box *gemini-reply*))
                  (list :state "ticket" :questions *gemini-questions*)))
         (answers (decision-protocol:decision-result-answers result)))
    (flet ((p (answer key)
             (cdr (assoc key (decision-protocol:distribution-mass
                              (decision-protocol:decision-answer-distribution answer))
                         :test #'equal))))
      (ok (= 0.75 (p (first answers) :true)))
      (ok (= 0.75 (p (second answers) :refund)))
      (ok (= 0.75 (p (third answers) "mid")))
      (ok (= 1.25 (decision-protocol:decision-answer-score (third answers)))))
    (testing "the reply names no model, so the requested one is recorded"
      (ok (equal "gemini-decision-2" (decision-protocol:decision-result-model result))))
    (ok (= 120 (decision-protocol:decision-usage-input-tokens
                (decision-protocol:decision-result-usage result))))
    (destructuring-bind (url headers content) (rest (car box))
      (ok (equal "https://generativelanguage.googleapis.com/v1beta/decisions" url))
      (testing "the key goes in Google's header, not as a bearer token"
        (ok (equal "g-key" (cdr (assoc "x-goog-api-key" headers :test #'equal))))
        (ng (assoc "authorization" headers :test #'equal)))
      (let* ((sent (stack-json:decode content))
             (questions (gethash "questions" sent))
             (criteria (gethash "criteria" (gethash "damaged" questions))))
        (ok (equal "ticket" (gethash "input" sent)))
        (ok (equal "visible damage" (gethash "true_description" criteria)))
        (ok (equal "looks new" (gethash "false_description" criteria)))
        (ok (equal "send money back"
                   (gethash "refund" (gethash "criteria" (gethash "route" questions)))))
        (ok (equal '("low" "mid" "high")
                   (coerce (gethash "criteria" (gethash "severity" questions)) 'list)))))))

(deftest gemini-images-and-json-state
  (let ((box (list nil))
        (reply "{\"answers\":{\"q\":{\"type\":\"noul\",\"noul\":0.5}}}"))
    (decision-protocol:decide
     (%gemini (%capture-fn box reply))
     (list :state (list (cons "photo" (%png))
                        (cons "other" (decision-protocol:make-decision-image
                                       :url "https://example.test/a.png")))
           :questions '((:type :noul :id :q :instructions "Same item?"))))
    (let ((input (coerce (gethash "input" (stack-json:decode (fourth (car box)))) 'list)))
      (ok (equal '("text" "text" "image" "text" "image")
                 (mapcar (lambda (block) (gethash "type" block)) input)))
      (testing "the JSON state says image N where the image was"
        (ok (equal "image 1"
                   (gethash "photo" (stack-json:decode (gethash "text" (first input)))))))
      (ok (equal "AQID" (gethash "data" (third input))))
      (ok (equal "image/png" (gethash "mime_type" (third input))))
      (ok (equal "https://example.test/a.png" (gethash "uri" (fifth input)))))))

(deftest gemini-refuses-what-it-cannot-take
  (let ((backend (%gemini (%reply 200 "{}"))))
    (dolist (question (list '(:type :box :id :q :instructions "mug")
                            (list :type :noul :id :q :instructions (list "same as" (%png)))
                            (list :type :choice :id :q :criteria (list :a (%png) :b "b"))))
      (ok (signals (decision-protocol:decide backend (list :state "s"
                                                           :questions (list question)))
                   'decision-protocol:decision-unsupported)))
    (ok (= 1000 (decision-protocol:backend-limit backend nil :questions)))))

(deftest gemini-error-text
  (let ((c (handler-case
               (decision-protocol:decide
                (%gemini (%reply 400 "{\"error\":{\"code\":\"safety\",\"message\":\"blocked\"}}"))
                '(:state "s" :questions ((:type :noul :id :q))))
             (decision-protocol:decision-error (c) c))))
    (ok (search "blocked" (princ-to-string c)))))
