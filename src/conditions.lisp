(in-package #:optimize-backend-osqp)

;;; What the backend signals of its own. Conditions of cl-stack-osqp pass
;;; through as they are.

(define-condition osqp-not-converged (optimize-error)
  ((status :initarg :status :reader osqp-not-converged-status)
   (statistics :initarg :statistics :reader osqp-not-converged-statistics))
  (:report (lambda (condition stream)
             (let ((statistics (osqp-not-converged-statistics condition)))
               (format stream "OSQP stopped before its tolerances were met: status ~S after ~D iteration~:P (primal residual ~A, dual residual ~A)."
                       (osqp-not-converged-status condition)
                       (getf statistics :iterations)
                       (getf statistics :prim-res)
                       (getf statistics :dual-res)))))
  (:documentation "OSQP stopped before its tolerances were met: an -inaccurate status, its
iteration limit or its time limit. Signalled by BACKEND-SOLVE inside two
restarts. CONTINUE runs OSQP on from where it stopped, with the same limits
again; after an -infeasible-inaccurate status OSQP keeps no iterate and its
next run starts from zero, so CONTINUE then gives that run one iteration
limit more than the run that just ended (still within the budget).
ACCEPT-ANSWER takes OSQP's verdict as it stands, with the coarser accuracy
its measurements give. Unhandled it is an error: the backend never returns
an unconverged answer on its own."))

(setf (documentation 'osqp-not-converged-status 'function)
      "The OSQP status CONDITION stopped with: :solved-inaccurate,
:primal-infeasible-inaccurate, :dual-infeasible-inaccurate,
:max-iter-reached or :time-limit-reached."
      (documentation 'osqp-not-converged-statistics 'function)
      "The statistics of the solve when CONDITION was signalled, a plist as
OSQP-BACKEND-STATISTICS gives: :iterations counts every iteration of the
solve so far, and :accuracy is what ACCEPT-ANSWER would state.")

(defun accept-answer (&optional condition)
  "Invoke the restart ACCEPT-ANSWER of an OSQP-NOT-CONVERGED: take OSQP's
verdict as it stands. As CL:CONTINUE: with CONDITION only a restart of that
condition is taken, and without such a restart the value is NIL."
  (let ((restart (find-restart 'accept-answer condition)))
    (when restart
      (invoke-restart restart))))

(define-condition osqp-undecided (optimize-error)
  ((status :initarg :status :reader osqp-undecided-status))
  (:report (lambda (condition stream)
             (format stream "OSQP did not decide the problem: its run ended with the status ~S and no numbers an answer can be made of."
                     (osqp-undecided-status condition))))
  (:documentation "OSQP ended in a status that is not an answer, or gave an infinity, a NaN
or a certificate of zeros where an answer needs numbers."))
