(in-package #:optimize-backend-osqp/tests)

;;; OSQP stopped before its tolerances were met: OSQP-NOT-CONVERGED, an
;;; OPTIMIZE-ERROR, inside the restarts CONTINUE and ACCEPT-ANSWER. A small
;;; iteration limit among the settings makes it happen on any problem.

(defun short-backend (limit)
  "A backend whose OSQP runs stop after LIMIT iterations."
  (new-backend :settings (list :max-iter limit)))

(deftest not-converged-is-an-error-when-unhandled
  (let ((backend (short-backend 10)))
    (ok (signals (setf *sink* (solve (production-problem) :backend backend))
            'be:osqp-not-converged))
    (ok (signals (setf *sink* (solve (production-problem) :backend backend))
            'optimize-error))
    (ok (signals (setf *sink* (solve (production-problem) :backend backend))
            'error))))

(deftest not-converged-carries-the-status-and-the-statistics
  (let ((backend (short-backend 10))
        (seen '()))
    (handler-case (solve (production-problem) :backend backend)
      (be:osqp-not-converged (condition)
        (setf seen (list (be:osqp-not-converged-status condition)
                         (be:osqp-not-converged-statistics condition)
                         (princ-to-string condition)))))
    (destructuring-bind (status statistics report) seen
      (ok (member status *unconverged-statuses*))
      ;; the run was stopped by the limit, so it made exactly that many
      (ok (eql (getf statistics :iterations) 10))
      (ok (eq (getf statistics :status) status))
      (ok (typep (getf statistics :prim-res) 'double-float))
      (ok (typep (getf statistics :dual-res) 'double-float))
      (ok (and (stringp report) (plusp (length report)))))))

(deftest not-converged-offers-two-restarts
  (let ((seen '()))
    (handler-case
        (handler-bind ((be:osqp-not-converged
                         (lambda (condition)
                           (setf seen (list (and (find-restart 'continue condition) t)
                                            (and (find-restart 'be:accept-answer condition) t))))))
          (solve (production-problem) :backend (short-backend 10)))
      (be:osqp-not-converged () nil))
    (ok (equal seen '(t t)))))

(deftest accept-answer-without-its-restart-returns-nil
  ;; as CL:CONTINUE does
  (ok (null (be:accept-answer)))
  (ok (null (be:accept-answer (make-condition 'simple-error :format-control "other")))))

(deftest it-is-not-a-budget
  ;; with no budget OSQP's own limit is the only one, and reaching it is not
  ;; OPTIMIZE-BUDGET-EXCEEDED
  (let ((budgets 0))
    (ok (signals (setf *sink*
                       (handler-bind ((optimize-budget-exceeded
                                        (lambda (condition)
                                          (declare (ignore condition))
                                          (incf budgets))))
                         (solve (production-problem) :backend (short-backend 10))))
            'be:osqp-not-converged))
    (ok (zerop budgets)))
  ;; a budget OSQP's limit comes before is still not exceeded
  (ok (signals (setf *sink* (solve (production-problem) :backend (short-backend 10)
                                                        :budget 100000))
          'be:osqp-not-converged))
  ;; a budget that comes first is
  (let ((budgets '()))
    (let ((solution (handler-bind ((optimize-budget-exceeded
                                     (lambda (condition)
                                       (push (optimize-budget-exceeded-budget condition)
                                             budgets))))
                      (solve (production-problem) :backend (short-backend 10) :budget 4))))
      (ok (eq (solution-status solution) :budget))
      (ok (equal budgets '(4))))))

;;; ACCEPT-ANSWER: OSQP's verdict as it stands

(deftest-parametrize accept-answer-takes-the-last-iterate
    ((limit) :rows '((10) (40) (80)))
  (let* ((backend (short-backend limit))
         (statuses '())
         (solution (handler-bind ((be:osqp-not-converged
                                    (lambda (condition)
                                      (push (be:osqp-not-converged-status condition) statuses)
                                      (be:accept-answer condition))))
                     (solve (production-problem) :backend backend)))
         (accuracy (solution-accuracy solution)))
    (ok (= (length statuses) 1))
    (ok (eq (solution-status solution) :optimal))
    (ok (not (solution-exact-p solution)))
    (ok (equal (mapcar #'car (solution-values solution)) '(x y)))
    (ok (every #'double-p (mapcar #'cdr (solution-values solution))))
    ;; the larger of the backend's accuracy and what the measurements give
    (ok (and (rationalp accuracy) (>= accuracy (rational 1d-6))))
    (ok (eql (statistic backend :accuracy) accuracy))
    (ok (eql (statistic backend :iterations) limit))
    (ok (eq (statistic backend :status) (first statuses)))
    ;; and the answer is within it: the optimum is 34
    (ok (within-p (solution-objective solution) 34 accuracy))))

(deftest an-accepted-answer-far-from-converged-is-coarse
  ;; ten iterations are nowhere near: the accuracy it states is coarser than
  ;; the 1/1000 a caller's limit asks for, and the judgement says so
  (let* ((solution (handler-bind ((be:osqp-not-converged #'be:accept-answer))
                     (solve (production-problem) :backend (short-backend 10))))
         (judgement (acceptance:judge solution :facts '((:accuracy-limit 1/1000)))))
    (ok (> (solution-accuracy solution) 1/1000))
    (ok (not (acceptance:judgement-accepted-p judgement)))
    (ok (not (result-of judgement '(not (:coarse)))))))

(deftest the-statistics-are-facts-for-a-caller-s-criteria
  ;; a purpose that wants OSQP's own verdict to be :solved
  (flet ((judged (backend solution)
           (acceptance:judgement-accepted-p
            (acceptance:judge
             solution
             :criteria (acceptance:extend-criteria
                        acceptance:*default-criteria*
                        :goal '(and (:answered) (not (:contradicted)) (:osqp-status :solved)))
             :facts (list (list :osqp-status (statistic backend :status)))))))
    (let* ((backend (new-backend))
           (solution (solve (production-problem) :backend backend)))
      (ok (judged backend solution)))
    (let* ((backend (short-backend 40))
           (solution (handler-bind ((be:osqp-not-converged #'be:accept-answer))
                       (solve (production-problem) :backend backend))))
      (ok (not (judged backend solution))))))

(deftest accept-answer-on-an-unconverged-infeasible-problem
  ;; whatever OSQP's verdict after a few iterations, the accepted answer is
  ;; an answer of the protocol, not exact, with its accuracy
  (let* ((backend (short-backend 3))
         (solution (handler-bind ((be:osqp-not-converged #'be:accept-answer))
                     (solve (three-rows-problem) :backend backend)))
         (accuracy (solution-accuracy solution)))
    (ok (member (solution-status solution) '(:optimal :infeasible :unbounded)))
    (ok (not (solution-exact-p solution)))
    (ok (and (rationalp accuracy) (plusp accuracy)))
    (ok (eql (statistic backend :accuracy) accuracy))))

;;; CONTINUE: OSQP runs on from where it stopped, with the same limits again

(deftest-parametrize continue-runs-osqp-on
    ((name limit) :rows '((production 10) (production 7) (production 40)
                          (projection 3) (cross-term 4)))
  (multiple-value-bind (problem values objective duals)
      (fixed-optimum name)
    (let* ((backend (short-backend limit))
           (reports '())
           (solution (handler-bind ((be:osqp-not-converged
                                      (lambda (condition)
                                        (push (getf (be:osqp-not-converged-statistics condition)
                                                    :iterations)
                                              reports)
                                        ;; a run that never converges fails the test
                                        (when (< (length reports) 5000)
                                          (continue condition)))))
                       (solve problem :backend backend)))
           (stops (length reports)))
      (ok (plusp stops))
      ;; each stop comes after LIMIT more iterations of the same run
      (ok (equal (reverse reports)
                 (loop for k from 1 to stops collect (* k limit))))
      ;; the last stretch converged within the limit
      (ok (< (* stops limit) (statistic backend :iterations)))
      (ok (<= (statistic backend :iterations) (* (1+ stops) limit)))
      (ok (eq (statistic backend :status) :solved))
      ;; and the answer is the answer
      (expect-optimum problem solution values objective duals))))

(deftest continue-then-accept
  (let* ((backend (short-backend 10))
         (stops 0)
         (solution (handler-bind ((be:osqp-not-converged
                                    (lambda (condition)
                                      (incf stops)
                                      (if (< stops 3)
                                          (continue condition)
                                          (be:accept-answer condition)))))
                     (solve (production-problem) :backend backend))))
    (ok (= stops 3))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (statistic backend :iterations) 30))
    (ok (within-p (solution-objective solution) 34 (solution-accuracy solution)))))
