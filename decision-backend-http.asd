(defsystem "decision-backend-http"
  :version "0.3.1"
  :description "HTTP System One backend for decision-protocol (Kev sidecar / hosted Jev)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "decision-protocol" "0.2.0") "http-protocol" (:version "json-protocol" "0.22.0") "secrets-protocol/store" "encoding-protocol")
  :properties (:cl-repo
               (:ci (:with ("http-backend-dexador"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend")
               (:file "openai")
               (:file "gemini"))
  :in-order-to ((test-op (test-op "decision-backend-http/tests"))))

(defsystem "decision-backend-http/tests"
  :depends-on ("decision-backend-http" "secrets-protocol/store" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "features-test")
               (:file "openai-test")
               (:file "gemini-test")
               (:file "demo-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
