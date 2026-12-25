(in-package #:optimize-backend-osqp/tests)

;;; Generated problems against the exact backends: the same status, and an
;;; answer within the accuracy it states. This is where the rule that decides
;;; the stated accuracy is fixed: whatever the backend reads from OSQP's
;;; measurements, the error of the objective everywhere, and of each value
;;; where the optimum is unique, is within the accuracy the answer states,
;;; and that accuracy is no coarser than 1/1000.

(defun expect-accepted-with-the-optimum (solution optimum)
  "SOLUTION is accepted by the criteria of the accepted suite: the default
ones, an accuracy no coarser than 1/1000 and, when the problem has an
objective, an objective interval that holds OPTIMUM."
  (ok (acceptance:judgement-accepted-p
       (acceptance:judge solution
                         :facts (list* '(:accuracy-limit 1/1000)
                                       (when optimum
                                         `((:at-least :objective 0 ,optimum)
                                           (:at-most :objective 0 ,optimum))))))))

(defun expect-the-answer-of (oracle problem)
  "The answer of a fresh OSQP-BACKEND to PROBLEM has the status ORACLE, an
exact backend, finds, and is that kind of answer within its accuracy."
  (let* ((expected (solve problem :backend oracle))
         (status (solution-status expected))
         (solution (answer problem)))
    (ok (eq (solution-status solution) status))
    (ecase status
      (:optimal
       (let ((accuracy (expect-inexact solution))
             (optimum (solution-objective expected)))
         (ok (equal (mapcar #'car (solution-values solution))
                    (mapcar #'variable-name (problem-variables problem))))
         (ok (every #'double-p (mapcar #'cdr (solution-values solution))))
         (ok (if optimum
                 (within-p (solution-objective solution) optimum accuracy)
                 (null (solution-objective solution))))
         (expect-accepted-with-the-optimum solution optimum)))
      (:infeasible (expect-farkas problem solution))
      (:unbounded (expect-unbounded problem solution)))))

;;; Linear problems against optimize-backend-simplex

(deftest-parametrize generated-linear-problems-agree-with-the-exact-simplex
    ((seed) :rows (loop for seed from 0 below 60 collect (list seed)))
  (expect-the-answer-of (make-instance 'simplex-backend) (random-problem seed)))

(deftest-parametrize generated-4x5-linear-problems-agree-with-the-exact-simplex
    ((seed) :rows (loop for seed from 0 below 40 collect (list seed)))
  (expect-the-answer-of (make-instance 'simplex-backend)
                        (random-problem seed :variables 4 :constraints 5)))

;;; Convex quadratic problems against optimize-backend-qp. The quadratic part
;;; of this family is often singular, so the optimal point need not be
;;; unique: status and objective.

(deftest-parametrize generated-quadratic-problems-agree-with-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 40 collect (list seed)))
  (expect-the-answer-of (exact-backend) (random-quadratic-problem seed)))

(deftest-parametrize generated-3x3-quadratic-problems-agree-with-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 40 collect (list seed)))
  (expect-the-answer-of (exact-backend)
                        (random-quadratic-problem seed :variables 3 :constraints 3)))

(deftest-parametrize generated-4x5-quadratic-problems-agree-with-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 30 collect (list seed)))
  (expect-the-answer-of (exact-backend)
                        (random-quadratic-problem seed :variables 4 :constraints 5
                                                       :squares 3)))

;;; Strictly convex problems: one optimal point, so the values are compared

(defun expect-the-one-optimum (problem)
  "PROBLEM, strictly convex and feasible, is answered with the exact QP
backend's point and objective, each within the accuracy the answer states."
  (let* ((exact (solve problem :backend (exact-backend)))
         (solution (answer problem)))
    ;; the fixture: convex, with an optimum
    (ok (eq (problem-convex-p problem) t))
    (ok (eq (solution-status exact) :optimal))
    (ok (eq (solution-status solution) :optimal))
    (let ((accuracy (expect-inexact solution)))
      (ok (loop for (name . value) in (solution-values solution)
                always (within-p value (solution-value exact name) accuracy)))
      (ok (within-p (solution-objective solution) (solution-objective exact) accuracy))
      (expect-accepted-with-the-optimum solution (solution-objective exact)))))

(deftest-parametrize strictly-convex-3x3-problems-have-the-exact-point
    ((seed) :rows (loop for seed from 0 below 30 collect (list seed)))
  (expect-the-one-optimum (convex-problem seed 3 3)))

(deftest-parametrize strictly-convex-5x4-problems-have-the-exact-point
    ((seed) :rows (loop for seed from 0 below 20 collect (list seed)))
  (expect-the-one-optimum (convex-problem seed 5 4)))

(deftest-parametrize strictly-convex-6x6-problems-have-the-exact-point
    ((seed) :rows (loop for seed from 0 below 12 collect (list seed)))
  (expect-the-one-optimum (convex-problem seed 6 6)))

(deftest-parametrize strictly-convex-problems-at-another-accuracy
    ((accuracy) :rows '((1/1000) (1d-4) (1d-8)))
  (dotimes (seed 10)
    (let* ((problem (convex-problem seed 4 3))
           (exact (solve problem :backend (exact-backend)))
           (solution (solve problem :backend (new-backend :accuracy accuracy)))
           (stated (solution-accuracy solution)))
      (ok (eq (solution-status solution) :optimal))
      (ok (and (rationalp stated) (>= stated (rational accuracy))))
      (ok (loop for (name . value) in (solution-values solution)
                always (within-p value (solution-value exact name) stated)))
      (ok (within-p (solution-objective solution) (solution-objective exact) stated)))))
