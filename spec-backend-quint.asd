(defsystem "spec-backend-quint"
  :version "0.3.0"
  :description "Quint backend for spec-protocol: emit .qnt, drive quint typecheck/run/test/verify/compile"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "spec-protocol" "0.3.0") (:version "process-protocol" "0.20.0") "json-protocol" (:version "cl-stack-pathlib" "0.3.0") "babel")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "emit")
               (:file "backend"))
  :in-order-to ((test-op (test-op "spec-backend-quint/tests"))))

(defsystem "spec-backend-quint/tests"
  :depends-on ("spec-backend-quint" "process-backend-uiop" "json-backend-jzon"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "emit-test")
               (:file "quint-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
