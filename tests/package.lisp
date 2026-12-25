(defpackage #:optimize-backend-osqp/tests
  (:use #:cl #:rove #:optimize-protocol)
  (:local-nicknames (#:be #:optimize-backend-osqp)
                    (#:osqp #:cl-stack-osqp)
                    (#:acceptance #:optimize-protocol/acceptance))
  (:import-from #:optimize-protocol/conformance
                #:run-conformance
                #:random-problem
                #:random-quadratic-problem
                #:random-soft-problem
                #:random-squared-problem)
  (:import-from #:optimize-backend-qp
                #:qp-backend)
  (:import-from #:optimize-backend-simplex
                #:simplex-backend)
  (:export #:run-with-osqp))
