(in-package #:optimize-backend-osqp/tests)

;;; Strengths, squared levels, :lex and sessions. The backend declares none
;;; of them: they work through the protocol's stages and its re-solving
;;; session, in doubles. An answer made by stages states no accuracy in
;;; optimize-protocol 0.4.0, so these tests state their own tolerances
;;; (*layout-tolerance*, *staged-tolerance*).

;;; Least-squares layouts

(deftest-parametrize the-layout-optimum-is-what-the-exact-backend-finds
    ((seed panels) :rows '((1 3) (2 6) (3 9)))
  ;; the fixture: the widths worked out without a solver are the exact ones
  (multiple-value-bind (least wishes weights width) (layout-data seed panels)
    (declare (ignore wishes weights))
    (let ((optimum (layout-optimum seed panels))
          (exact (solve (layout-problem seed panels) :backend (exact-backend))))
      (ok (= (reduce #'+ optimum) width))
      (ok (every #'>= optimum least))
      ;; some panels are at their least width and some are not
      (ok (some #'= optimum least))
      (ok (some #'> optimum least))
      (ok (eq (solution-status exact) :optimal))
      (ok (equal (mapcar #'cdr (solution-values exact)) optimum)))))

(defun expect-layout (seed panels)
  "The layout SEED names is answered with the exact widths, within
*LAYOUT-TOLERANCE*, and its required row and bounds hold within it. Returns
the solution."
  (let* ((problem (layout-problem seed panels))
         (optimum (layout-optimum seed panels))
         (solution (answer problem))
         (found (solution-values solution)))
    (ok (eq (solution-status solution) :optimal))
    (ok (not (solution-exact-p solution)))
    (ok (equal (mapcar #'car found) (layout-names panels)))
    (ok (every #'double-p (mapcar #'cdr found)))
    ;; the required rows, checked: the widths add up and none is too small
    (ok (rows-hold-within-p problem found *layout-tolerance*))
    (ok (loop for (nil . width) in found
              for expected in optimum
              always (within-p width expected *layout-tolerance*)))
    solution))

(deftest-parametrize layouts-the-exact-backend-solves
    ((seed panels) :rows '((1 3) (2 6) (3 9) (4 12) (5 24) (6 40) (7 60)))
  ;; sizes the exact QP backend solves in under a second: 60 panels take it
  ;; about a tenth of one, 100 about one (SBCL 2.6.11, Windows x86-64)
  (let* ((problem (layout-problem seed panels))
         (exact (solve problem :backend (exact-backend)))
         (solution (expect-layout seed panels)))
    (ok (loop for (name . width) in (solution-values solution)
              always (within-p width (solution-value exact name) *layout-tolerance*)))
    ;; the wishes missed, by the same amounts
    (ok (loop for (id . amount) in (solution-violations exact)
              always (within-p (or (cdr (assoc id (solution-violations solution))) 0)
                               amount *layout-tolerance*)))))

(deftest-parametrize layouts-beyond-the-exact-backend
    ((seed panels) :rows '((8 300) (9 600)))
  ;; the exact QP backend takes seconds at 130 panels and its time grows
  ;; with about the fourth power of the size; here the required row and the
  ;; bounds are checked by arithmetic, and the widths against the optimum
  ;; worked out without a solver
  (expect-layout seed panels))

;;; A re-solving session on a layout

(defun expect-session-update (session expected-status)
  "UPDATE of SESSION gives EXPECTED-STATUS, as the exact backend does on the
session's problem, and when it is :optimal the exact widths within
*LAYOUT-TOLERANCE*."
  (let* ((before (session-values session))
         (status (nth-value 1 (update session)))
         (exact (solve (session-problem session) :backend (exact-backend))))
    (ok (eq (solution-status exact) expected-status))
    (ok (eq status expected-status))
    (ok (eq (session-status session) expected-status))
    (if (eq expected-status :optimal)
        (ok (loop for (name . width) in (session-values session)
                  always (within-p width (solution-value exact name) *layout-tolerance*)))
        (ok (equal (session-values session) before)))))

(deftest a-session-on-a-layout
  (let* ((backend (new-backend))
         (session (make-session (layout-problem 2 6) :backend backend))
         (names (layout-names 6))
         (first-panel (first names))
         (second-panel (second names))
         (third-panel (third names)))
    (ok (typep session 'session))
    (ok (eq (session-backend session) backend))
    (expect-session-update session :optimal)
    (ok (equal (mapcar #'car (session-values session)) names))
    ;; drag the first panel: a strong wish above the weak ones
    (add-edit-variable session first-panel :strong)
    (suggest-value session first-panel 120)
    (expect-session-update session :optimal)
    (ok (within-p (session-value session first-panel) 120 *layout-tolerance*))
    (suggest-value session first-panel 90)
    (expect-session-update session :optimal)
    (ok (within-p (session-value session first-panel) 90 *layout-tolerance*))
    ;; below its least width the panel stops there
    (suggest-value session first-panel 10)
    (expect-session-update session :optimal)
    (ok (within-p (session-value session first-panel)
                  (variable-lower (first (problem-variables (session-problem session))))
                  *layout-tolerance*))
    ;; a required cap on another panel, below the width it had
    (ok (> (session-value session third-panel) 60))
    (add-constraint session `(:constraint cap (<= ,third-panel 50)))
    (expect-session-update session :optimal)
    (ok (within-p (session-value session third-panel) 50 *layout-tolerance*))
    ;; a row that cannot hold: the status says so and the widths stay
    (add-constraint session `(:constraint impossible (>= ,second-panel 100000)))
    (expect-session-update session :infeasible)
    (remove-constraint session 'impossible)
    (expect-session-update session :optimal)
    (remove-edit-variable session first-panel)
    (expect-session-update session :optimal)))

;;; Generated problems with strengths, squared levels and :lex against the
;;; exact QP backend. Each stage is held on the doubles of the stage before
;;; (optimize-protocol#5), so a later stage can be infeasible by the error of
;;; an earlier one, and OSQP then stops short of its tolerances. The policy
;;; of these tests is the caller's: take the answer as it stands. Either way
;;; the answer must be within *STAGED-TOLERANCE* of the exact one.

(defun as-list (objective)
  (if (listp objective) objective (list objective)))

(defun expect-the-staged-answer (problem)
  (let* ((exact (solve problem :backend (exact-backend)))
         (status (solution-status exact))
         (solution (handler-bind ((be:osqp-not-converged #'be:accept-answer))
                     (answer problem)))
         (found (solution-values solution)))
    (ok (eq (solution-status solution) status))
    (ok (not (solution-exact-p solution)))
    (if (eq status :optimal)
        (progn
          (ok (rows-hold-within-p problem found *staged-tolerance*))
          ;; level by level, the totals of the violations
          (ok (loop for expected in (problem-violation-totals problem (solution-values exact))
                    for total in (problem-violation-totals problem found)
                    always (within-p total expected *staged-tolerance*)))
          ;; and every objective
          (ok (loop for expected in (as-list (solution-objective exact))
                    for objective in (as-list (solution-objective solution))
                    always (within-p objective expected *staged-tolerance*)))
          (ok (= (length (as-list (solution-objective solution)))
                 (length (as-list (solution-objective exact))))))
        (ok (null found)))))

(deftest-parametrize generated-problems-with-strengths-are-close-to-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 60 collect (list seed)))
  (expect-the-staged-answer (random-soft-problem seed)))

(deftest-parametrize generated-problems-with-squared-levels-are-close-to-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 60 collect (list seed)))
  (expect-the-staged-answer (random-squared-problem seed)))

(deftest-parametrize generated-wider-problems-with-strengths-are-close-to-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 30 collect (list seed)))
  (expect-the-staged-answer (random-soft-problem seed :variables 3 :constraints 3 :soft 3)))

(deftest-parametrize generated-wider-problems-with-squared-levels-are-close-to-the-exact-qp
    ((seed) :rows (loop for seed from 0 below 30 collect (list seed)))
  (expect-the-staged-answer (random-squared-problem seed :variables 3 :constraints 3 :soft 3)))
