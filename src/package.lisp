(defpackage #:decision-backend-http
  (:use #:cl)
  (:local-nicknames (#:dec #:decision-protocol)
                    (#:http.p #:http-protocol)
                    (#:json #:json-protocol)
                    (#:enc #:encoding-protocol)
                    (#:sec #:secrets-protocol))
  (:export #:+default-systemone-base-url+
           #:+default-systemone-model+
           #:http-decision-backend
           #:http-decision-backend-p
           #:make-http-decision-backend
           #:make-jev-decision-backend
           #:jev-decision-backend
           #:openai-decision-backend
           #:make-openai-decision-backend
           #:gemini-decision-backend
           #:make-gemini-decision-backend
           #:+default-gemini-base-url+
           #:+default-gemini-model+
           #:encode-gemini-request
           #:decode-gemini-response
           #:+default-openai-base-url+
           #:+default-openai-model+
           #:encode-openai-request
           #:decode-openai-response
           #:use-http-decision-backend
           #:+default-jev-base-url+
           #:http-decision-base-url
           #:http-decision-api-key
           #:http-decision-default-model
           #:http-decision-secret-ref
           #:http-decision-secret-store
           #:http-decision-request-fn
           #:http-decision-timeout
           #:encode-systemone-request
           #:decode-systemone-response
           #:decode-systemone-answers))

(in-package #:decision-backend-http)
