(in-package #:optimize-backend-osqp/tests)

;;; The test-op: this package's tests, then the protocol's conformance suite
;;; on the backend, unmodified. The backend does not declare :exact, so
;;; RUN-CONFORMANCE runs the accepted suite of optimize-protocol 0.4.0: on
;;; every problem the status is the reference backend's, and every :optimal
;;; answer is accepted by the default criteria with an accuracy no coarser
;;; than 1/1000 and an objective interval that holds the reference optimum.
;;; The exact suite is not claimed and not run.

(defun run-with-osqp ()
  "Run the tests of this package, then the optimize-protocol conformance
suite on an OSQP-BACKEND with the default accuracy. True only when both
passed. The test-op of optimize-backend-osqp/tests calls this."
  (let ((own (rove:run-suite '#:optimize-backend-osqp/tests))
        (conformance (run-conformance (make-instance 'be:osqp-backend))))
    (and own conformance t)))
