(defsystem "a2a-protocol"
  :version "0.8.1"
  :description "CLOS Agent2Agent protocol for cl-stack (A2A 1.0)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "rpc-protocol" "0.3.0") "json-protocol" "json-backend-jzon"
               "secrets-protocol" "crypto-backend-ironclad"
               (:version "concurrency-protocol" "0.1.1")
               (:version "datetime-protocol" "0.8.0")
               ;; wire types are stack-schema classes (#24)
               (:version "schema-protocol" "0.3.6")
               ;; slot names of schema slots (already under schema-protocol)
               "closer-mop")
  :properties (:cl-repo (:ci (:with ("dissect"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "json")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "a2a-protocol/tests"))))

(defsystem "a2a-protocol/tests"
  :depends-on ("a2a-protocol" "rpc-backend-inprocess"
               ;; loopback HTTP: serve-a2a with :authenticate (#15)
               (:version "rpc-backend-http" "0.3.0")
               "http-server-backend-hunchentoot" "http-backend-async" "event-backend-libuv" "usocket"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               ;; #24 contract: wire types are stack-schema classes
               (:version "schema-protocol" "0.3.6"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "retry-test")
               (:file "wire-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
