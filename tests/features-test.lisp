(in-package #:decision-backend-http/tests)

(defun %png ()
  (decision-protocol:make-decision-image
   :octets (coerce '(1 2 3) '(vector (unsigned-byte 8))) :format :png))

(defun %jev (request-fn)
  (decision-backend-http:make-jev-decision-backend
   :api-key "k" :request-fn request-fn))

(defun %reply (status body &optional retry-after)
  (lambda (&rest args)
    (declare (ignore args))
    (values status body retry-after)))

(defun %answers-body (&rest answers)
  (stack-json:encode (%ht "model" "jev-1.16.0" "answers" (apply #'%ht answers))))

(defun %failure (status body &optional retry-after)
  (handler-case (decision-protocol:decide (%jev (%reply status body retry-after)) (%req))
    (decision-protocol:decision-error (c) c)))

(deftest-parametrize incomplete-answers-are-schema-errors
    ((question answer)
     :ids ("noul-missing" "noul-null" "noul-above-1" "choice-without-mass"
           "unknown-option" "score-level-missing" "box-edge-missing")
     ('(:type :noul :id :q) "{\"type\":\"noul\"}")
     ('(:type :noul :id :q) "{\"type\":\"noul\",\"noul\":null}")
     ('(:type :noul :id :q) "{\"type\":\"noul\",\"noul\":1.5}")
     ('(:type :choice :id :q :criteria (:a "a")) "{\"type\":\"choice\",\"choice\":\"a\"}")
     ('(:type :choice :id :q :criteria (:a "a"))
      "{\"type\":\"choice\",\"probabilities\":{\"zzz\":1}}")
     ('(:type :score :id :q :criteria ("l" "h"))
      "{\"type\":\"score\",\"probabilities\":{\"0\":1}}")
     ('(:type :box :id :q)
      "{\"type\":\"box\",\"box\":{\"top\":0,\"left\":0,\"right\":1}}"))
  (let ((body (format nil "{\"model\":\"m\",\"answers\":{\"q\":~a}}" answer)))
    (ok (signals (decision-protocol:decide (%jev (%reply 200 body))
                                           (list :state "s" :questions (list question)))
                 'decision-protocol:decision-schema-error))))

(deftest false-first-keeps-the-yes-side
  (let* ((result (decision-protocol:decide
                  (%jev (%reply 200 (%answers-body "q" (%ht "type" "noul" "noul" 0.75))))
                  '(:state "s" :questions ((:type :noul :id :q
                                            :criteria (:false "no" :true "yes"))))))
         (mass (decision-protocol:distribution-mass
                (decision-protocol:decision-answer-distribution
                 (first (decision-protocol:decision-result-answers result))))))
    (ok (= 0.75d0 (cdr (assoc :true mass))))))

(deftest error-replies
  (testing "Jev puts the text under detail"
    (let ((c (%failure 400 "{\"detail\":\"images not enabled\"}")))
      (ok (search "images not enabled" (princ-to-string c))))
    (let ((c (%failure 422 "{\"detail\":[{\"loc\":[\"body\"],\"msg\":\"field required\"}]}")))
      (ok (typep c 'decision-protocol:decision-schema-error))
      (ok (search "field required" (princ-to-string c)))))
  (testing "an error object"
    (ok (search "bad key" (princ-to-string
                           (%failure 401 "{\"error\":{\"message\":\"bad key\"}}")))))
  (testing "429 has the wait"
    (let ((c (%failure 429 "{}" "7")))
      (ok (typep c 'decision-protocol:decision-rate-limited))
      (ok (eql 7 (decision-protocol:decision-rate-limited-retry-after c))))
    (ok (null (decision-protocol:decision-rate-limited-retry-after (%failure 429 "")))))
  (testing "a proxy page is not a schema error"
    (ok (typep (%failure 502 "<html>Bad gateway</html>")
               'decision-protocol:decision-unavailable)))
  (testing "overloaded"
    (ok (typep (%failure 529 "{}") 'decision-protocol:decision-unavailable))))

(deftest plain-text-error-bodies
  (ok (search "requires an accepted credential"
              (princ-to-string (%failure 401 "policy requires an accepted credential
"))))
  (testing "no markup, and no colon for an empty body"
    (ng (search "gateway" (princ-to-string (%failure 502 "  <html>Bad gateway</html>"))))
    (ok (equal "decision error: HTTP 401" (princ-to-string (%failure 401 " ")))))
  (testing "a long body is cut"
    (ok (< (length (princ-to-string (%failure 400 (make-string 5000 :initial-element #\x))))
           300))))

(deftest jev-capabilities-and-limits
  (let ((backend (%jev (%reply 200 "{}"))))
    (ng (decision-protocol:backend-supports-p backend :permute))
    (ng (decision-protocol:backend-supports-p backend :separate))
    (ok (decision-protocol:backend-supports-p backend :box))
    (ok (signals (decision-protocol:decide
                  backend
                  (list :questions (list (list :type :score :id :q
                                               :criteria (loop for i below 11
                                                               collect (format nil "~d" i))))))
                 'decision-protocol:decision-schema-error))))

(deftest images-become-assets
  (let* ((box (list nil))
         (photo (%png))
         (badge (%png))
         (backend (%jev (%capture-fn box (%answers-body
                                          "same" (%ht "type" "noul" "noul" 0.5)
                                          "kind" (%ht "type" "choice" "probabilities"
                                                      (%ht "a" 0.5 "b" 0.5)))))))
    (decision-protocol:decide
     backend
     (list :state (list (cons "photo" photo))
           :questions (list (list :type :noul :id :same
                                  :instructions (list "Same person in `photo` as in" badge))
                            (list :type :choice :id :kind
                                  :criteria (list :a photo :b "other")))))
    (let* ((sent (stack-json:decode (fourth (car box))))
           (assets (gethash "assets" sent))
           (reference (gethash "photo" (gethash "state" sent)))
           (questions (gethash "questions" sent)))
      (ok (= 2 (hash-table-count assets)))
      (ok (equal "AQID" (gethash "data_base64" (gethash reference assets))))
      (ok (equal "png" (gethash "format" (gethash reference assets))))
      (ok (equal reference
                 (gethash "a" (gethash "criteria" (gethash "kind" questions)))))
      (testing "instruction parts are one sentence that names the other asset"
        (let ((text (gethash "instructions" (gethash "same" questions))))
          (ok (eql 0 (search "Same person in `photo` as in image-" text)))
          (ok (loop for key being the hash-keys of assets
                      thereis (and (not (equal key reference)) (search key text))))))
      (ok (equal "true" (cdr (assoc "typesafe-danger-zone-images" (third (car box))
                                    :test #'equal)))))))

(deftest image-url-is-unsupported
  (ok (signals (decision-protocol:decide
                (%jev (%reply 200 "{}"))
                (list :state (decision-protocol:make-decision-image
                              :url "https://example.test/a.png")
                      :questions '((:type :noul :id :q))))
               'decision-protocol:decision-unsupported)))

(deftest text-requests-send-no-image-header
  (let ((box (list nil)))
    (decision-protocol:decide (%jev (%capture-fn box)) (%req))
    (ng (assoc "typesafe-danger-zone-images" (third (car box)) :test #'equal))
    (ng (gethash "assets" (stack-json:decode (fourth (car box)))))))

(deftest box-answer-round-trip
  (let* ((box (list nil))
         (backend (%jev (%capture-fn
                         box (%answers-body
                              "mug" (%ht "type" "box"
                                         "box" (%ht "top" 0.25 "bottom" 0.75
                                                    "left" 0.5 "right" 1)
                                         "confidence" 0.9)))))
         (answer (first (decision-protocol:decision-result-answers
                         (decision-protocol:decide
                          backend (list :state (list (cons "photo" (%png)))
                                        :questions '((:type :box :id :mug
                                                      :instructions "the mug in `photo`")))))))
         (question (gethash "mug" (gethash "questions"
                                           (stack-json:decode (fourth (car box)))))))
    (ok (equal "box" (gethash "type" question)))
    (ng (nth-value 1 (gethash "criteria" question)))
    (ok (decision-protocol:box-answer-p answer))
    (ok (= 0.9d0 (decision-protocol:answer-confidence answer)))
    (ok (equal '(50 25 100 75)
               (multiple-value-list
                (decision-protocol:box-region-pixels
                 (decision-protocol:box-answer-region answer) 100 100))))))

(deftest none-outcome
  (let* ((box (list nil))
         (backend (decision-backend-http:make-http-decision-backend
                   :capabilities '(:batch :none)
                   :request-fn (%capture-fn
                                box (%answers-body
                                     "risk" (%ht "type" "choice" "none_probability" 0.4
                                                 "probabilities" (%ht "allow" 0.8 "deny" 0.2))))))
         (result (decision-protocol:decide
                  backend (list :state "s" :allow-none t :questions (list (%choice-q))))))
    (ok (eq t (gethash "allow_none" (stack-json:decode (fourth (car box))))))
    (ok (= 0.4d0 (decision-protocol:decision-answer-none-probability
                  (first (decision-protocol:decision-result-answers result)))))))
