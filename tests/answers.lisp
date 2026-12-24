(in-package #:optimize-backend-osqp/tests)

;;; Fixed problems: optima with values, objective and duals, infeasible
;;; problems with a Farkas certificate, unbounded problems with a point and a
;;; ray, the answers without OSQP, and the judgement of an answer.

;;; The fixtures first: the exact backends confirm what the docstrings work
;;; out by hand. These call nothing of the backend under test.

(deftest-parametrize fixed-optima-are-what-the-exact-backend-finds
    ((name) :rows (mapcar #'list *fixed-optima*))
  (multiple-value-bind (problem values objective duals) (fixed-optimum name)
    (let ((exact (solve problem :backend (exact-backend))))
      (ok (eq (solution-status exact) :optimal))
      (ok (equal (solution-values exact) values))
      (ok (= (solution-objective exact) objective))
      (ok (null (set-exclusive-or (solution-duals exact) duals :test #'equal)))
      (ok (eq (check-certificate problem (solution-certificate exact)) t)))))

(deftest-parametrize fixed-problems-without-an-optimum-are-so-for-the-exact-backend
    ((name status) :rows '((two-rows :infeasible) (three-rows :infeasible)
                           (row-against-bounds :infeasible)
                           (row-below-lower :infeasible)
                           (equality-against-bounds :infeasible)
                           (infeasible-and-unbounded :infeasible)
                           (crossed-bounds :infeasible) (false-row :infeasible)
                           (half-line :unbounded) (line :unbounded)
                           (flat-quadratic :unbounded)))
  (let ((problem (ecase name
                   ((two-rows three-rows row-against-bounds row-below-lower
                              equality-against-bounds infeasible-and-unbounded
                              crossed-bounds false-row)
                    (infeasible-problem name))
                   (half-line (half-line-problem))
                   (line (line-problem))
                   (flat-quadratic (flat-quadratic-problem)))))
    (ok (eq (solution-status (solve problem :backend (exact-backend))) status))))

;;; Optima

(deftest-parametrize fixed-optima
    ((name) :rows (mapcar #'list *fixed-optima*))
  (multiple-value-bind (problem values objective duals) (fixed-optimum name)
    (let* ((backend (new-backend))
           (solution (solve problem :backend backend)))
      (ok (eq (solution-problem solution) problem))
      (expect-optimum problem solution values objective duals)
      ;; the accuracy aimed for is the least an answer states
      (ok (>= (solution-accuracy solution) (rational 1d-6)))
      (ok (eql (statistic backend :accuracy) (solution-accuracy solution)))
      ;; the data of a certificate, in doubles
      (ok (eq (first (solution-certificate solution)) :optimal))
      (ok (equal (certificate-part solution :values) (solution-values solution)))
      (ok (equal (certificate-part solution :duals) (solution-duals solution))))))

(deftest-parametrize fixed-optima-at-another-accuracy
    ((accuracy) :rows '((1/1000) (1d-4) (1/100000) (1d-8)))
  (dolist (name *fixed-optima*)
    (multiple-value-bind (problem values objective duals) (fixed-optimum name)
      (let ((solution (solve problem :backend (new-backend :accuracy accuracy))))
        (ok (>= (solution-accuracy solution) (rational accuracy)))
        (expect-optimum problem solution values objective duals)))))

(deftest an-answer-is-osqp-s-doubles-not-simple-fractions
  ;; the optimum is (1/3 1/3), which no double is: the answer is the doubles
  ;; OSQP computed, as the rationals they are
  (let* ((solution (answer (thirds-problem)))
         (accuracy (solution-accuracy solution)))
    (dolist (name '(x y))
      (let ((value (solution-value solution name)))
        (ok (double-p value))
        (ok (/= value 1/3))
        (ok (within-p value 1/3 accuracy))))
    (ok (/= (solution-objective solution) 2/3))
    (ok (within-p (solution-objective solution) 2/3 accuracy))
    (dolist (id '(p q))
      (let ((dual (cdr (assoc id (solution-duals solution)))))
        (ok (double-p dual))
        (ok (/= dual 1/3))
        (ok (within-p dual 1/3 accuracy))))))

(deftest a-problem-without-an-objective
  ;; any point of the region will do: 0 <= x <= 4, x + y = 3, y >= 1
  (let* ((problem (make-problem :variables '((x :lower 0 :upper 4) (y :lower 1))
                                :constraints '((:constraint sum (= (+ x y) 3)))))
         (solution (answer problem))
         (accuracy (expect-inexact solution)))
    (ok (eq (solution-status solution) :optimal))
    (ok (null (solution-objective solution)))
    (ok (equal (mapcar #'car (solution-values solution)) '(x y)))
    (ok (rows-hold-within-p problem (solution-values solution) accuracy))
    ;; nothing to price: every dual is zero within the accuracy
    (ok (loop for (nil . dual) in (solution-duals solution)
              always (within-p dual 0 accuracy)))
    (ok (acceptance:judgement-accepted-p (acceptance:judge solution)))))

(deftest a-bound-of-ten-to-the-thirty-is-no-bound-to-osqp
  (let ((huge (expt 10 30)))
    ;; the bound that would stop the objective is not there for OSQP
    (ok (eq (solution-status
             (answer (make-problem :variables `((x :upper ,huge))
                                   :objective '(:maximize x))))
            :unbounded))
    ;; where it plays no part the answer is the same
    (let ((problem (make-problem :variables `((x :lower 0 :upper ,huge))
                                 :objective '(:minimize x))))
      (expect-optimum problem (answer problem) '((x . 0)) 0 '(((:lower x) . 1))))))

(deftest a-constant-row-that-holds-is-dropped
  (let* ((problem (make-problem :variables '((x :lower 0) (y :lower 0))
                                :constraints '((:constraint always (<= 0 1))
                                               (:constraint c1 (<= (+ x (* 2 y)) 14))
                                               (:constraint c2 (>= (- (* 3 x) y) 0))
                                               (:constraint c3 (<= (- x y) 2))
                                               (:constraint also (= 2 2)))
                                :objective '(:maximize (+ (* 3 x) (* 4 y)))))
         (backend (new-backend))
         (solution (solve problem :backend backend)))
    (expect-optimum problem solution '((x . 6) (y . 4)) 34 '((c1 . 7/3) (c3 . 2/3)))
    (ok (null (assoc 'always (solution-duals solution))))
    (ok (null (assoc 'also (solution-duals solution))))
    (ok (plusp (statistic backend :iterations)))))

;;; Judging: acceptance is the judgement for this backend

(deftest-parametrize fixed-optima-are-accepted
    ((name) :rows (mapcar #'list *fixed-optima*))
  (multiple-value-bind (problem values objective) (fixed-optimum name)
    (declare (ignore values))
    (let ((solution (answer problem)))
      (ok (acceptance:judgement-accepted-p (acceptance:judge solution)))
      ;; with the two additions of the accepted suite: an accuracy no coarser
      ;; than 1/1000 and an objective interval that holds the optimum
      (ok (acceptance:judgement-accepted-p
           (acceptance:judge solution
                             :facts `((:accuracy-limit 1/1000)
                                      (:at-least :objective 0 ,objective)
                                      (:at-most :objective 0 ,objective)))))
      (multiple-value-bind (accepted judgement)
          (acceptance:accept solution :facts '((:accuracy-limit 1/1000)))
        (ok (eq accepted solution))
        (ok (acceptance:judgement-accepted-p judgement))))))

(defun result-of (judgement goal)
  "Whether GOAL, one of the goals of the default criteria, held in JUDGEMENT."
  (let ((entry (assoc goal (acceptance:judgement-results judgement) :test #'equal)))
    (assert entry () "no result for ~S" goal)
    (cdr entry)))

(deftest a-stricter-purpose-refuses-the-answer
  (let ((solution (answer (production-problem))))
    ;; worth at least 35: the optimum is 34, and the whole interval is below
    (let ((judgement (acceptance:judge solution :facts '((:at-least :objective 0 35)))))
      (ok (not (acceptance:judgement-accepted-p judgement)))
      (ok (eq (acceptance:judgement-status judgement) :optimal))
      (ok (result-of judgement '(:answered)))
      (ok (not (result-of judgement '(not (:contradicted)))))
      (ok (result-of judgement '(not (:coarse)))))
    ;; worth at least 33 it is
    (ok (acceptance:judgement-accepted-p
         (acceptance:judge solution :facts '((:at-least :objective 0 33)))))
    ;; a variable that must stay below 5: x is 6
    (ok (not (acceptance:judgement-accepted-p
              (acceptance:judge solution :facts '((:at-most :value x 5))))))
    ;; an accuracy finer than a float backend states
    (let ((judgement (acceptance:judge solution
                                       :facts '((:accuracy-limit 1/1000000000000000000)))))
      (ok (not (acceptance:judgement-accepted-p judgement)))
      (ok (result-of judgement '(not (:contradicted))))
      (ok (not (result-of judgement '(not (:coarse))))))))

(deftest a-strict-purpose-wants-the-exact-backend
  ;; the known optimum as both limits, and crossing not good enough: an
  ;; interval of doubles always crosses, a point on its limit does not
  (let ((facts '((:at-least :objective 0 34) (:at-most :objective 0 34)
                 (:strict :objective)))
        (problem (production-problem)))
    (let* ((solution (answer problem))
           (judgement (acceptance:judge solution :facts facts))
           (seen '()))
      (ok (not (acceptance:judgement-accepted-p judgement)))
      (ok (result-of judgement '(not (:contradicted))))
      (ok (not (result-of judgement '(not (:unsure)))))
      (ok (signals (setf *sink* (acceptance:accept solution :facts facts))
              'acceptance:optimize-not-accepted))
      ;; USE-BACKEND solves the same problem on the exact backend
      (multiple-value-bind (accepted judgement)
          (handler-bind ((acceptance:optimize-not-accepted
                           (lambda (condition)
                             (push (acceptance:judgement-solution
                                    (acceptance:optimize-not-accepted-judgement condition))
                                   seen)
                             (use-backend (exact-backend) condition))))
            (acceptance:accept solution :facts facts))
        (ok (equal seen (list solution)))
        (ok (solution-exact-p accepted))
        (ok (= (solution-objective accepted) 34))
        (ok (acceptance:judgement-accepted-p judgement))))))

;;; Infeasible problems

(deftest-parametrize infeasible-problems-carry-a-farkas-certificate
    ((name multipliers)
     :rows '((two-rows ((a . -1) (b . 1)))
             (three-rows ((a . 1) (b . -1) (c . -1/2)))
             (row-against-bounds ((c . -1) ((:upper x) . 1) ((:upper y) . 1)))
             (row-below-lower ((r . 1) ((:lower x) . -1)))
             (equality-against-bounds ((e . 1) ((:lower x) . -1) ((:lower y) . -1)))
             (infeasible-and-unbounded ((lo . -1) (hi . 1)))))
  (let* ((problem (infeasible-problem name))
         (backend (new-backend))
         (solution (solve problem :backend backend))
         (accuracy (solution-accuracy solution))
         (found (certificate-part solution :multipliers)))
    (expect-farkas problem solution)
    ;; the hand-made certificate is itself one: the fixture, by arithmetic
    (ok (loop for variable in (problem-variables problem)
              always (zerop (loop for (id . multiplier) in multipliers
                                  sum (* multiplier
                                         (or (cdr (assoc (variable-name variable)
                                                         (third (row-of problem id))))
                                             0))))))
    (ok (minusp (loop for (id . multiplier) in multipliers
                      sum (* multiplier (fourth (row-of problem id))))))
    ;; the certificate of each of these is unique up to its scale, which the
    ;; largest entry fixes
    (ok (loop for (id) in (problem-rows problem)
              always (within-p (or (cdr (assoc id found :test #'equal)) 0)
                               (or (cdr (assoc id multipliers :test #'equal)) 0)
                               accuracy)))
    (ok (member (statistic backend :runs) '(1 2)))
    (ok (eq (statistic backend :status) :primal-infeasible))
    ;; an answer without values is not accepted
    (ok (not (acceptance:judgement-accepted-p (acceptance:judge solution))))))

;;; Unbounded problems

(deftest-parametrize unbounded-problems-carry-a-point-and-a-ray
    ((name ray)
     :rows '((half-line ((x . -1)))
             (line ((x . 1) (y . 1/2)))
             (flat-quadratic ((x . -1) (y . 0)))))
  (let* ((problem (ecase name
                    (half-line (half-line-problem))
                    (line (line-problem))
                    (flat-quadratic (flat-quadratic-problem))))
         (backend (new-backend))
         (solution (solve problem :backend backend))
         (accuracy (solution-accuracy solution))
         (found (certificate-part solution :ray)))
    (expect-unbounded problem solution)
    ;; each of these has one direction of descent
    (ok (loop for (variable . expected) in ray
              always (within-p (or (cdr (assoc variable found)) 0) expected accuracy)))
    (ok (eql (statistic backend :runs) 2))
    (ok (eq (statistic backend :status) :solved))
    (ok (not (acceptance:judgement-accepted-p (acceptance:judge solution))))))

(deftest dual-infeasible-and-infeasible-is-infeasible
  ;; OSQP may see the falling objective first; the rows decide
  (let* ((problem (infeasible-and-unbounded-problem))
         (solution (answer problem)))
    (ok (eq (solution-status solution) :infeasible))
    (expect-farkas problem solution)))

;;; Answered without OSQP, in this order: a false constant row, crossed
;;; bounds, no variables. Exact arithmetic over the problem, so the exact
;;; checker accepts these certificates; the answers are still not marked
;;; exact.

(defun expect-answered-without-osqp (backend)
  (ok (eql (statistic backend :iterations) 0))
  (ok (eq (statistic backend :status) :unsolved)))

(deftest-parametrize a-false-constant-row
    ((relation multiplier) :rows '(((<= 1 0) 1) ((>= 0 1) -1) ((= 0 1) -1) ((= 1 0) 1)))
  (let* ((problem (false-row-problem relation))
         (backend (new-backend))
         (solution (solve problem :backend backend)))
    (ok (eq (solution-status solution) :infeasible))
    (expect-inexact solution)
    (ok (equal (solution-certificate solution)
               `(:infeasible :multipliers ((never . ,multiplier)))))
    (ok (eq (check-certificate problem (solution-certificate solution)) t))
    (expect-answered-without-osqp backend)))

(deftest the-first-false-row-answers
  (let* ((problem (make-problem :variables '((x :lower 3 :upper 1))
                                :constraints '((:constraint fine (<= x 4))
                                               (:constraint holds (<= 0 1))
                                               (:constraint first-false (>= 0 2))
                                               (:constraint second-false (<= 1 0)))))
         (backend (new-backend))
         (solution (solve problem :backend backend)))
    ;; before the later false row, and before the crossed bounds of x
    (ok (equal (solution-certificate solution)
               '(:infeasible :multipliers ((first-false . -1)))))
    (ok (eq (check-certificate problem (solution-certificate solution)) t))
    (expect-answered-without-osqp backend)))

(deftest crossed-bounds
  (let* ((problem (crossed-bounds-problem))
         (backend (new-backend))
         (solution (solve problem :backend backend)))
    (ok (eq (solution-status solution) :infeasible))
    (expect-inexact solution)
    (ok (equal (solution-certificate solution)
               '(:infeasible :multipliers (((:lower x) . -1) ((:upper x) . 1)))))
    (ok (eq (check-certificate problem (solution-certificate solution)) t))
    (expect-answered-without-osqp backend))
  ;; the first variable in declaration order
  (let* ((problem (make-problem :variables '((u :lower 0 :upper 5)
                                             (v :lower 2 :upper 1)
                                             (w :lower 9 :upper 0))))
         (solution (answer problem)))
    (ok (equal (solution-certificate solution)
               '(:infeasible :multipliers (((:lower v) . -1) ((:upper v) . 1)))))))

(deftest no-variables
  (let* ((problem (make-problem))
         (backend (new-backend))
         (solution (solve problem :backend backend)))
    (ok (eq (solution-status solution) :optimal))
    (expect-inexact solution)
    (ok (null (solution-values solution)))
    (ok (null (solution-duals solution)))
    (ok (null (solution-objective solution)))
    (expect-answered-without-osqp backend))
  ;; a constant objective is the protocol's to compute
  (let ((solution (answer (make-problem :objective '(:minimize 7)
                                        :constraints '((:constraint holds (<= 0 1)))))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) 7))
    (ok (not (solution-exact-p solution))))
  ;; a false row comes first here too
  (let ((solution (answer (make-problem :constraints '((:constraint never (>= 0 1)))))))
    (ok (equal (solution-certificate solution)
               '(:infeasible :multipliers ((never . -1)))))))
