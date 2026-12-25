(defsystem "optimize-backend-osqp"
  :version "0.1.0"
  :description "optimize-protocol backend on the OSQP solver (native, convex quadratic problems)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.4.0")
               (:version "cl-stack-osqp" "1.0.0.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend")
               (:file "conditions")
               (:file "model")
               (:file "answer")
               (:file "solve"))
  :in-order-to ((test-op (test-op "optimize-backend-osqp/tests"))))

(defsystem "optimize-backend-osqp/tests"
  :version "0.1.0"
  :description "Tests of optimize-backend-osqp, and the accepted conformance suite of optimize-protocol on it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("optimize-backend-osqp"
               "optimize-protocol/conformance"
               "optimize-protocol/acceptance"
               (:version "optimize-backend-qp" "0.1.0")
               (:version "optimize-backend-simplex" "0.1.1")
               (:version "rove" "0.15.1"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "problems")
               (:file "backend")
               (:file "answers")
               (:file "convergence")
               (:file "budget")
               (:file "generated")
               (:file "staged")
               (:file "run"))
  :perform (test-op (o c)
                    (unless (symbol-call :optimize-backend-osqp/tests
                                         :run-with-osqp)
                      (error "tests failed for ~A" (component-name c)))))
