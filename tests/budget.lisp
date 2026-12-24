(in-package #:optimize-backend-osqp/tests)

;;; Budget. A step is one ADMM iteration, plus one closing step: a solve
;;; whose OSQP runs make N iterations in all takes N + 1 steps, and an
;;; answer without OSQP takes 1. N is read from the statistics, never
;;; written here: the tests state the law.

(defun budget-run (problem budget allowance)
  "PROBLEM solved on a fresh backend under BUDGET; each time it runs out
ALLOWANCE more steps are allowed with STORE-VALUE, or none when ALLOWANCE is
NIL. Three values: the solution, the budgets the condition reported, first
signal first, and the backend."
  (let ((backend (new-backend))
        (reported '()))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (push (optimize-budget-exceeded-budget condition) reported)
                               (when allowance
                                 (store-value allowance condition)))))
              (solve problem :backend backend :budget budget))
            (reverse reported)
            backend)))

(deftest budget-zero-runs-out
  (dolist (problem (list (production-problem) (projection-problem) (two-rows-problem)
                         (half-line-problem) (crossed-bounds-problem) (make-problem)))
    (multiple-value-bind (solution reported backend) (budget-run problem 0 nil)
      (expect-out-of-budget solution)
      (ok (equal reported '(0)))
      ;; OSQP was not run
      (ok (eql (statistic backend :iterations) 0)))))

(deftest budget-exceeded-is-signalled-not-an-error
  ;; with no handler the answer is a :budget solution
  (expect-out-of-budget (solve (production-problem) :backend (new-backend) :budget 3))
  (expect-out-of-budget (solve (two-rows-problem) :backend (new-backend) :budget 1))
  (expect-out-of-budget (solve (half-line-problem) :backend (new-backend) :budget 2)))

(deftest a-budget-answer-states-the-backend-s-accuracy
  (dolist (accuracy '(1/1000 1d-4 1d-8))
    (expect-out-of-budget (solve (production-problem)
                                 :backend (new-backend :accuracy accuracy)
                                 :budget 2)
                          accuracy)))

(deftest-parametrize budget-is-iterations-plus-one
    ((name) :rows '((production) (free) (thirds) (projection) (cross-term) (no-rows)
                    (two-rows) (three-rows) (half-line) (flat-quadratic)
                    (crossed-bounds) (false-row) (no-variables)))
  (let* ((problem (ecase name
                    (production (production-problem))
                    (free (free-problem))
                    (thirds (thirds-problem))
                    (projection (projection-problem))
                    (cross-term (cross-term-problem))
                    (no-rows (no-rows-problem))
                    (two-rows (two-rows-problem))
                    (three-rows (three-rows-problem))
                    (half-line (half-line-problem))
                    (flat-quadratic (flat-quadratic-problem))
                    (crossed-bounds (crossed-bounds-problem))
                    (false-row (false-row-problem))
                    (no-variables (make-problem))))
         (free-backend (new-backend))
         (free-solution (solve problem :backend free-backend))
         (status (solution-status free-solution))
         (iterations (statistic free-backend :iterations))
         (steps (1+ iterations)))
    (ok (member status '(:optimal :infeasible :unbounded)))
    (ok (typep iterations '(integer 0)))
    ;; a budget of exactly the steps is enough, and the count and the answer
    ;; are the same
    (multiple-value-bind (solution reported backend) (budget-run problem steps nil)
      (ok (eq (solution-status solution) status))
      (ok (null reported))
      (ok (eql (statistic backend :iterations) iterations))
      (ok (equal (solution-certificate solution) (solution-certificate free-solution))))
    ;; one below runs out, once
    (multiple-value-bind (solution reported) (budget-run problem (1- steps) nil)
      (expect-out-of-budget solution)
      (ok (equal reported (list (1- steps)))))
    ;; allowed one step at a time it runs out once per step, and reports the
    ;; budget it was given each time
    (multiple-value-bind (solution reported backend) (budget-run problem 0 1)
      (ok (eq (solution-status solution) status))
      (ok (= (length reported) steps))
      (ok (every #'zerop reported))
      (ok (eql (statistic backend :iterations) iterations))
      (ok (equal (solution-certificate solution) (solution-certificate free-solution))))
    ;; STORE-VALUE goes on to the same answer
    (multiple-value-bind (solution reported) (budget-run problem (1- steps) 1)
      (ok (= (length reported) 1))
      (expect-same-answer problem solution status)
      (ok (equal (solution-certificate solution) (solution-certificate free-solution))))
    (multiple-value-bind (solution reported) (budget-run problem 0 steps)
      (ok (= (length reported) 1))
      (expect-same-answer problem solution status))
    ;; seven steps at a time from three: as many signals as it takes to
    ;; reach the steps
    (multiple-value-bind (solution reported) (budget-run problem 3 7)
      (ok (eq (solution-status solution) status))
      (ok (= (length reported) (max 0 (ceiling (- steps 3) 7)))))
    ;; more than enough changes nothing
    (multiple-value-bind (solution reported backend) (budget-run problem (+ steps 1000) nil)
      (ok (eq (solution-status solution) status))
      (ok (null reported))
      (ok (eql (statistic backend :iterations) iterations)))))

(deftest no-budget-is-no-limit
  (dolist (name *fixed-optima*)
    (let ((problem (fixed-optimum name))
          (signalled nil))
      (let ((solution (handler-bind ((optimize-budget-exceeded
                                       (lambda (condition)
                                         (declare (ignore condition))
                                         (setf signalled t))))
                        (solve problem :backend (new-backend)))))
        (ok (eq (solution-status solution) :optimal))
        (ok (not signalled))))))
