(defpackage #:optimize-backend-osqp
  (:use #:cl #:optimize-protocol)
  (:local-nicknames (#:osqp #:cl-stack-osqp))
  (:documentation "A backend of optimize-protocol on the OSQP solver: linear and convex
quadratic problems, answered in OSQP's doubles with a stated accuracy.")
  (:export #:osqp-backend
           #:osqp-backend-accuracy
           #:osqp-backend-settings
           #:osqp-backend-statistics
           #:osqp-not-converged
           #:osqp-not-converged-status
           #:osqp-not-converged-statistics
           #:accept-answer))
