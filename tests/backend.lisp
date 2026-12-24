(in-package #:optimize-backend-osqp/tests)

;;; The backend object: its surface, capabilities, the accuracy and settings
;;; arguments, statistics, what loading does, and what the protocol refuses
;;; before the backend runs.

(deftest surface
  (ok (find-class 'be:osqp-backend))
  (ok (fboundp 'be:osqp-backend-accuracy))
  (ok (fboundp 'be:osqp-backend-settings))
  (ok (fboundp 'be:osqp-backend-statistics))
  (ok (subtypep 'be:osqp-not-converged 'optimize-error))
  (ok (fboundp 'be:osqp-not-converged-status))
  (ok (fboundp 'be:osqp-not-converged-statistics))
  (ok (fboundp 'be:accept-answer)))

(deftest capabilities
  (ok (equal (backend-capabilities (new-backend)) '(:linear :quadratic :duals)))
  (ok (equal (backend-capabilities (new-backend :accuracy 1/1000 :settings '(:max-iter 50)))
             '(:linear :quadratic :duals))))

;;; accuracy: a positive real, at most 1/1000

(deftest accuracy-default
  (ok (eql (be:osqp-backend-accuracy (new-backend)) 1d-6)))

(deftest-parametrize accuracy-is-kept-as-given
    ((accuracy) :rows '((1/1000) (1/100000) (1d-4) (1f-5) (1d-8) (1/1000000000)))
  (ok (eql (be:osqp-backend-accuracy (new-backend :accuracy accuracy)) accuracy)))

(deftest-parametrize accuracy-of-another-kind-is-a-type-error
    ((accuracy) :rows '((0) (0d0) (-1/1000000) (-1d-6) (1/999) (1/100) (1) (2d0)
                        (nil) (:fine) ("1d-6") (#c(1 1)) ((1 2))))
  (ok (signals (setf *sink* (new-backend :accuracy accuracy)) 'type-error)))

;;; settings: a plist of cl-stack-osqp settings over the backend's own

(deftest settings-default
  (ok (null (be:osqp-backend-settings (new-backend)))))

(deftest settings-are-kept-as-given
  (let ((settings (list :max-iter 500 :rho 0.5d0)))
    (ok (equal (be:osqp-backend-settings (new-backend :settings settings))
               '(:max-iter 500 :rho 0.5d0)))))

(deftest settings-lie-over-the-backend-s-own
  ;; polishing is the backend's choice; the caller's settings turn it off
  (let ((polished (new-backend))
        (plain (new-backend :settings '(:polishing nil))))
    (let ((solution (solve (projection-problem) :backend polished)))
      (ok (eq (solution-status solution) :optimal))
      (ok (eq (statistic polished :polish) :success)))
    (let* ((solution (solve (projection-problem) :backend plain))
           (accuracy (solution-accuracy solution)))
      (ok (eq (solution-status solution) :optimal))
      (ok (eq (statistic plain :polish) :not-performed))
      ;; without polishing the answer is OSQP's iterate, and still within
      ;; the accuracy it states
      (ok (and (rationalp accuracy) (>= accuracy (rational 1d-6))))
      (ok (within-p (solution-value solution 'x) 1/2 accuracy))
      (ok (within-p (solution-value solution 'y) 3/2 accuracy))
      (ok (within-p (solution-objective solution) 1/2 accuracy)))))

(deftest an-unknown-setting-is-the-binding-s-error-at-the-first-solve
  (let ((backend (new-backend :settings '(:no-such-setting 1))))
    (ok (equal (be:osqp-backend-settings backend) '(:no-such-setting 1)))
    (ok (signals (setf *sink* (solve (production-problem) :backend backend))
            'osqp:osqp-argument-error))))

(deftest a-setting-osqp-refuses-is-the-binding-s-error
  (let ((backend (new-backend :settings '(:eps-abs -1))))
    (ok (signals (setf *sink* (solve (production-problem) :backend backend))
            'osqp:osqp-error))))

(deftest-parametrize infeasibility-tolerances-are-the-accuracy-of-an-answer-without-an-optimum
    ((primal dual) :rows '((1d-5 1d-7) (1d-7 1d-5) (1d-4 1d-4)))
  (let ((settings (list :eps-prim-inf primal :eps-dual-inf dual)))
    ;; :infeasible states the tolerance of the certificate OSQP gave
    (let ((solution (solve (two-rows-problem) :backend (new-backend :settings settings))))
      (ok (eq (solution-status solution) :infeasible))
      (ok (eql (solution-accuracy solution) (rational primal)))
      (expect-farkas (two-rows-problem) solution))
    ;; :unbounded rests on both runs and states the larger
    (let ((solution (solve (half-line-problem) :backend (new-backend :settings settings))))
      (ok (eq (solution-status solution) :unbounded))
      (ok (eql (solution-accuracy solution) (rational (max primal dual))))
      (expect-unbounded (half-line-problem) solution))))

;;; Loading

(defun load-the-backend-again ()
  "Load every source file of optimize-backend-osqp again, in order, so that
all its top-level forms run as they do when the system is first loaded.
Returns the number of files. (A forced ASDF operation is refused inside the
test-op.)"
  (let ((count 0))
    (labels ((walk (component)
               (typecase component
                 (asdf:cl-source-file
                  (handler-bind ((warning #'muffle-warning))
                    (load (asdf:component-pathname component)))
                  (incf count))
                 (asdf:parent-component
                  (mapc #'walk (asdf:component-children component))))))
      (walk (asdf:find-system "optimize-backend-osqp")))
    count))

(deftest loading-leaves-the-default-backend-alone
  ;; already loaded, and nothing was registered
  (ok (not (typep *optimize-backend* 'be:osqp-backend)))
  (let ((*optimize-backend* nil))
    (ok (plusp (load-the-backend-again)))
    (ok (null *optimize-backend*))
    (ok (null (default-backend))))
  (let* ((mine (exact-backend))
         (*optimize-backend* mine))
    (load-the-backend-again)
    (ok (eq *optimize-backend* mine))
    (ok (eq (default-backend) mine)))
  ;; the backend still works after the reload
  (ok (eq (solution-status (answer (production-problem))) :optimal)))

;;; What SOLVE refuses before the backend runs

(defclass integer-stub () ()
  (:documentation "A backend that claims :integer and answers :budget."))

(defmethod backend-capabilities ((backend integer-stub))
  '(:linear :integer))

(defmethod backend-solve ((backend integer-stub) problem &key budget)
  (declare (ignore budget))
  (make-solution problem :budget))

(deftest integer-variables-are-refused
  (let ((problem (make-problem :variables '((x :kind :integer :lower 0 :upper 3))
                               :objective '(:maximize x)))
        (backend (new-backend))
        (stub (make-instance 'integer-stub))
        (seen '()))
    (ok (signals (setf *sink* (solve problem :backend backend)) 'optimize-unsupported))
    ;; the backend did not run
    (ok (null (be:osqp-backend-statistics backend)))
    ;; the restart goes on with another backend
    (let ((solution (handler-bind ((optimize-unsupported
                                     (lambda (condition)
                                       (setf seen (list (optimize-unsupported-backend condition)
                                                        (optimize-unsupported-missing condition)
                                                        (and (find-restart 'use-backend condition) t)))
                                       (use-backend stub condition))))
                      (solve problem :backend backend))))
      (ok (eq (first seen) backend))
      (ok (equal (second seen) '(:integer)))
      (ok (eq (third seen) t))
      (ok (eq (solution-status solution) :budget)))))

(deftest a-non-convex-objective-is-refused
  (let ((problem (make-problem :variables '((x :lower -1 :upper 1))
                               :objective '(:minimize (- (square x)))))
        (convex (make-problem :variables '((x :lower -1 :upper 1))
                              :objective '(:minimize (square (- x 2)))))
        (backend (new-backend))
        (seen '()))
    (ok (signals (setf *sink* (solve problem :backend backend)) 'optimize-non-convex))
    (ok (null (be:osqp-backend-statistics backend)))
    ;; USE-VALUE goes on with a problem the backend can take
    (let ((solution (handler-bind ((optimize-non-convex
                                     (lambda (condition)
                                       (setf seen (list (optimize-unsupported-backend condition)
                                                        (optimize-unsupported-missing condition)))
                                       (use-value convex condition))))
                      (solve problem :backend backend))))
      (ok (eq (first seen) backend))
      (ok (equal (second seen) '(:nonconvex)))
      (ok (eq (solution-problem solution) convex))
      ;; the nearest point of [-1, 1] to 2
      (expect-optimum convex solution '((x . 1)) 1 '(((:upper x) . -2))))))

;;; Statistics: a plist for the last solve on the backend

(deftest statistics-before-a-solve
  (ok (null (be:osqp-backend-statistics (new-backend)))))

(deftest statistics-of-an-optimum
  (let* ((backend (new-backend))
         (solution (solve (production-problem) :backend backend))
         (statistics (be:osqp-backend-statistics backend)))
    (ok (loop for key in *statistics-keys*
              always (not (eq (getf statistics key '#:missing) '#:missing))))
    (ok (typep (getf statistics :iterations) '(integer 1)))
    (ok (eql (getf statistics :runs) 1))
    (ok (eq (getf statistics :status) :solved))
    (ok (member (getf statistics :polish)
                '(:linsys-error :failed :not-performed :success :no-active-set)))
    (ok (loop for key in '(:prim-res :dual-res :duality-gap :rel-kkt-error)
              always (typep (getf statistics key) 'double-float)))
    ;; the accuracy is what the answer states
    (ok (rationalp (getf statistics :accuracy)))
    (ok (eql (getf statistics :accuracy) (solution-accuracy solution)))))

(deftest statistics-of-an-infeasible-answer
  (let* ((backend (new-backend))
         (solution (solve (two-rows-problem) :backend backend)))
    (ok (typep (statistic backend :iterations) '(integer 1)))
    (ok (eql (statistic backend :runs) 1))
    (ok (eq (statistic backend :status) :primal-infeasible))
    (ok (typep (statistic backend :prim-res) 'double-float))
    (ok (eql (statistic backend :accuracy) (solution-accuracy solution)))))

(deftest statistics-of-an-unbounded-answer
  ;; two runs: the one that found the direction, then the same rows with a
  ;; zero objective, which is the last and was solved
  (let* ((backend (new-backend))
         (solution (solve (half-line-problem) :backend backend)))
    (ok (eq (solution-status solution) :unbounded))
    (ok (typep (statistic backend :iterations) '(integer 2)))
    (ok (eql (statistic backend :runs) 2))
    (ok (eq (statistic backend :status) :solved))
    (ok (eql (statistic backend :accuracy) (solution-accuracy solution)))))

(deftest-parametrize statistics-of-an-answer-without-osqp
    ((name) :rows '((false-row) (crossed-bounds) (no-variables)))
  (let* ((problem (ecase name
                    (false-row (false-row-problem))
                    (crossed-bounds (crossed-bounds-problem))
                    (no-variables (make-problem))))
         (backend (new-backend))
         (solution (solve problem :backend backend))
         (statistics (be:osqp-backend-statistics backend)))
    (ok (eql (getf statistics :iterations) 0))
    (ok (eql (getf statistics :runs) 0))
    (ok (eq (getf statistics :status) :unsolved))
    (ok (eq (getf statistics :polish) :not-performed))
    (ok (loop for key in '(:prim-res :dual-res :duality-gap :rel-kkt-error)
              always (and (not (eq (getf statistics key '#:missing) '#:missing))
                          (null (getf statistics key)))))
    (ok (eql (getf statistics :accuracy) (solution-accuracy solution)))))

(deftest statistics-are-of-the-last-solve
  (let ((backend (new-backend))
        (alone (new-backend)))
    (solve (production-problem) :backend backend)
    (solve (false-row-problem) :backend backend)
    (ok (eql (statistic backend :iterations) 0))
    (ok (eq (statistic backend :status) :unsolved))
    (solve (two-rows-problem) :backend backend)
    (ok (eq (statistic backend :status) :primal-infeasible))
    (solve (projection-problem) :backend backend)
    (solve (projection-problem) :backend alone)
    (ok (equal (known-statistics backend) (known-statistics alone)))))

(deftest-parametrize the-same-problem-gives-the-same-statistics-and-answer
    ((name) :rows '((production) (thirds) (projection) (cross-term) (two-rows)
                    (half-line) (crossed-bounds)))
  (flet ((problem ()
           (ecase name
             (production (production-problem))
             (thirds (thirds-problem))
             (projection (projection-problem))
             (cross-term (cross-term-problem))
             (two-rows (two-rows-problem))
             (half-line (half-line-problem))
             (crossed-bounds (crossed-bounds-problem)))))
    (let* ((first-backend (new-backend))
           (first-solution (solve (problem) :backend first-backend))
           (first-statistics (known-statistics first-backend))
           (again (solve (problem) :backend first-backend))
           (second-backend (new-backend))
           (other (solve (problem) :backend second-backend)))
      ;; OSQP is deterministic: the same doubles, the same counts
      (ok (equal (known-statistics first-backend) first-statistics))
      (ok (equal (known-statistics second-backend) first-statistics))
      (ok (equal (solution-values again) (solution-values first-solution)))
      (ok (equal (solution-values other) (solution-values first-solution)))
      (ok (equal (solution-certificate other) (solution-certificate first-solution))))))
